"""
Prepare HAFS vortex-initialization (VI) input from HAFS restart files, all storms at once.

authors and history:
     -- 202112, Fortran sub_hafsvi_proc.f90 created by Yonghui Weng
     -- 202307, JungHoon Shin added vi_cloud
     -- 202611, Python version created by Yonghui Weng: all storms in one call, TC-vitals
                time interpolation, GFS/GDAS background
     -- 202611, run(args, storms): each storm from its own domains (hafsvi), by Yonghui Weng
     -- 202611, netCDF output (vi_io schema) instead of Fortran sequential records, by Yonghui Weng

Python port of hafsvi_preproc (hafs_datool_20261022, sub_hafsvi_proc.f90), extended to
  * handle every storm in a TC-vitals file in one call: storms whose centre is outside
    the restart domain, or with vmax <= --vi_threshold, are skipped;
  * take the storms at --in_date from TC-vitals or, if the file has no record at that time,
    interpolate each storm's position and intensity linearly in time between its records
    within 6 h before and after (extrapolate from the two records before if there is none
    after), as get_tc_info in sub_tcinfo.f90;
  * fill the part of each rotated lat-lon VI domain that the restart does not cover from
    a GFS/GDAS netCDF background (atm + sfc history files), blended with the restart over
    the relax zone at the restart domain edge. Without --bg_files the output
    follows the Fortran: 9.999e20 where the restart has no data.

    srun -N1 -n1 -c48 python -m hafs_datool hafsvi_preproc --in_dir RESTART --in_date 2025092918 \
        --bg_files gdas.t12z.atm.f006.nc gdas.t12z.sfc.f006.nc \
        --tc_vitals tcvitals --vi_threshold 9 --vortexradius 25 --res 0.20 \
        --nestdoms 0 --vi_cloud 2 --out_dir prep_guess

Output, one netCDF file per storm: {out_dir}/vi_inp_{res}_{stormid}.nc (e.g. vi_inp_0p20_09L.nc;
with nests the merge of nest NN is written to vi_inp_{res}_{stormid}_nestNN.nc), and the
TC-vitals lines of these storms (interpolated if so) in {out_dir}/tcvitals_{res}.vi. The VI file
schema of vi_io (classic CDF-5, the worker processes write their slabs in place), 3-D fields lowest
level first: pfull (Pa), t, q, u, v (earth, cell centres), w (lev); z (m), phalf (Pa) (ilev, the
interfaces); lon, lat; ak, bk; land, zorl (m), f10m; qc, qr, qi, qs, qg (vi_cloud >= 1), nci, ncr
(ice_nc, rain_nc; vi_cloud = 2). Global attributes: the rotated grid (rot_lon1 .. rot_lat2 = -+radius/2,
cen_lon in -180..180, cen_lat), storm_id, storm_name, date, res, vi_cloud, tcvitals.

Method
  * VI grid: rotated lat-lon centred on the storm, nx = ny = 2*int(radius/2/res+0.5)+1,
    geographic lon/lat from rtll in double precision.
  * Restart -> VI grid: the same nearest-point 5-point weights and relax zone as
    hafsvi_postproc (grid_weights/merge from hafs_datool.remap), restart T grid as source.
  * Background: GDAS model levels are interpolated in ln(p) to the restart's own hybrid
    levels (ak, bk) using the background surface pressure (z at interfaces in ln(p) of the
    interface pressure; constant beyond the column ends), then bilinearly to the VI grid.
    It is used where the restart weight is not 1, i.e. outside the restart domain and in
    the relax zone at its edge, as the "dst" field of the merge.
"""

import argparse
import glob
import os
import re
import sys
import time
from multiprocessing import get_context

os.environ.setdefault("HDF5_USE_FILE_LOCKING", "FALSE")   # before HDF5 loads

import numpy as np
import netCDF4 as nc
from scipy.spatial import cKDTree

from . import vi_io as vio
from .constants import G, MISSING
from .grids import domain_files, grid_var, nc_var, read_grid, rtll
from .remap import _xyz, grid_weights, merge
from .tcvitals import read_tcvitals
from .winds import fv3uv2earth, uv_coeff

# 3-D fields read level by level: VI variable -> (restart file, restart var, background var)
REC3D = {"t": ("core", "T", "tmp"), "q": ("tracer", "sphum", "spfh"), "w": ("core", "W", "dzdt"),
         "qc": ("tracer", "liq_wat", "clwmr"), "qr": ("tracer", "rainwat", "rwmr"),
         "qi": ("tracer", "ice_wat", "icmr"), "qs": ("tracer", "snowwat", "snmr"),
         "qg": ("tracer", "graupel", "grle"), "nci": ("tracer", "ice_nc", "nccice"),
         "ncr": ("tracer", "rain_nc", "nconrd")}
# 2-D fields from sfc_data: VI variable -> (restart var, scale, background var in the sfc file)
REC2D = {"land": ("slmsk", 1.0, "land"), "zorl": ("zorl", 0.01, "sfcr"), "f10m": ("f10m", 1.0, "f10m")}
VI_CLOUD = ("0", "1", "2")

S = {}        # state shared with the worker processes (fork)


def log(msg):
    print(f"[{time.strftime('%H:%M:%S')}] {msg}", flush=True)


def inside_domain(lon, lat, glon, glat, step=5):
    """True if (lon, lat) is inside the restart grid (glon/glat (ny, nx)), not on its edge."""
    sub_lon, sub_lat = glon[::step, ::step], glat[::step, ::step]
    xyz = _xyz(sub_lon, sub_lat)
    d, i = cKDTree(xyz).query(_xyz(np.array([lon]), np.array([lat]))[0])
    j, ii = np.unravel_index(i, sub_lon.shape)
    if j in (0, sub_lon.shape[0] - 1) or ii in (0, sub_lon.shape[1] - 1):
        return False
    spacing = np.linalg.norm(xyz[i] - xyz[np.ravel_multi_index((j, ii + 1), sub_lon.shape)])
    return d < 1.5 * spacing


def vi_grid(lon, lat, radius, res):
    """Rotated lat-lon VI grid as in hafsvi_preproc (single-precision inputs, double rtll)."""
    f32 = np.float32
    dlon = f32(res)
    nx = int(f32(f32(radius) / f32(2.0) / dlon) + f32(0.5)) * 2 + 1
    cen_lon = f32(lon)
    if -180.0 <= cen_lon < 0.0:
        cen_lon = f32(cen_lon + f32(360.0))
    cen_lat = f32(lat)
    rot = (dlon * (np.arange(1, nx + 1, dtype=f32) - f32((nx + 1) / 2.0))).astype(np.float64)
    glon, glat = rtll(rot[None, :], rot[:, None], float(cen_lon), float(cen_lat))
    glon, glat = glon.astype(f32), glat.astype(f32)
    if glon.min() < 0.0:
        glon = glon + f32(360.0)
    cen_lon180 = f32(cen_lon - f32(360.0)) if cen_lon > 180.0 else cen_lon
    return dict(nx=nx, ny=nx, glon=glon, glat=glat, cen_lon=cen_lon, cen_lon180=cen_lon180,
                cen_lat=cen_lat, half=f32(radius) / f32(2.0))


def out_names(vi_cloud):
    """The variables of a VI input file."""
    return [*vio.ATM, *vio.SURFACE, *vio.cloud_names(vi_cloud)]


def create_file(path, vg, nz, vi_cloud, ak, bk, attrs):
    """Create the VI input file (variables, attributes, grid); return the data offsets."""
    # lon in -180..180, made continuous for storms near the date line
    glon = np.where(vg["glon"] > 180.0, vg["glon"] - np.float32(360.0), vg["glon"])
    if vg["cen_lon180"] > 20.0:
        glon = np.where(glon < 0.0, glon + np.float32(360.0), glon)
    if vg["cen_lon180"] < -140.0:
        glon = np.where(glon > 0.0, glon - np.float32(360.0), glon)
    h = np.float32(vg["half"])
    grid = dict(rot_lon1=-h, rot_lat1=-h, rot_lon2=h, rot_lat2=h, cen_lon=np.float32(vg["cen_lon180"]),
                cen_lat=np.float32(vg["cen_lat"]))
    return vio.nc_create(path, vg["nx"], vg["ny"], nz, out_names(vi_cloud), dict(grid, **attrs),
                         dict(lon=glon, lat=vg["glat"], ak=ak, bk=bk))


def write_slab(path, offs, name, pos, a):
    """Write slab number pos (level, 0 = lowest) of variable name."""
    fd = os.open(path, os.O_WRONLY)
    try:
        vio.nc_put(fd, offs[name] + pos * a.size * 4, a)
    finally:
        os.close(fd)


def open_background(paths):
    """Identify the atm (has tmp) and sfc (has f10m) netCDF files."""
    atm = sfc = None
    for p in paths:
        with nc.Dataset(p) as ds:
            if "tmp" in ds.variables:
                atm = p
            elif "f10m" in ds.variables:
                sfc = p
    if atm is None or sfc is None:
        sys.exit(f"--bg_files needs a GFS/GDAS atm (tmp, ...) and sfc (f10m, ...) netCDF file: {paths}")
    return atm, sfc


def bg_read_task(t):
    path, var, k, j0, j1, cols = t
    with nc.Dataset(path) as ds:
        ds.set_auto_mask(False)
        v = ds[var]
        a = v[0, j0:j1, :] if k is None else v[0, k, j0:j1, :]
    return np.asarray(a, np.float32)[:, cols]


def vinterp_setup(lnp_src, lnp_tgt):
    """Indices/weights for linear interpolation in ln(p); constant beyond the column ends."""
    nl = lnp_src.shape[0]
    idx = np.empty(lnp_tgt.shape, np.int32)
    w = np.empty(lnp_tgt.shape, np.float32)
    for m in range(lnp_tgt.shape[0]):
        i = np.clip((lnp_src < lnp_tgt[m]).sum(0), 1, nl - 1)
        lo = np.take_along_axis(lnp_src, (i - 1)[None], 0)[0]
        hi = np.take_along_axis(lnp_src, i[None], 0)[0]
        idx[m] = i
        w[m] = np.clip((lnp_tgt[m] - lo) / (hi - lo), 0.0, 1.0)
    return idx, w


def vinterp(x, idx, w):
    lo = np.take_along_axis(x, idx - 1, 0)
    hi = np.take_along_axis(x, idx, 0)
    return (lo * (1.0 - w) + hi * w).astype(np.float32)


def prepare_background(pool, atm, sfc, needs, ak_h, bk_h, nz, vi_cloud, date):
    """Background on the restart's hybrid levels over the box of all needed VI points.

    needs: {storm: (lon, lat)} of the VI points that need background data.
    Returns (fields, interp) with fields[name] (nlev, nrow, ncol) or (nrow, ncol) on the
    background box and interp[storm] = (flat indices (4, npt), weights (4, npt)).
    """
    with nc.Dataset(atm) as ds:
        lon1d = np.asarray(ds["grid_xt"][:], np.float64)
        lat1d = np.asarray(ds["grid_yt"][:], np.float64)
        ak_b = np.asarray(ds.getncattr("ak"), np.float64)
        bk_b = np.asarray(ds.getncattr("bk"), np.float64)
        nlev_b = ds.dimensions["pfull"].size
        tv = ds["time"]
        valid = nc.num2date(tv[:], tv.units)[0]
    if valid.strftime("%Y%m%d.%H%M%S") != date:
        log(f"WARNING: background valid at {valid}, restart date {date}")
    nlon = lon1d.size
    dlon = 360.0 / nlon
    # fractional background indices of all needed points
    frac = {}
    for s, (lo, la) in needs.items():
        fc = (np.mod(lo, 360.0) - lon1d[0]) / dlon
        fr = np.interp(-la, -lat1d, np.arange(lat1d.size, dtype=np.float64))
        frac[s] = (fc, fr)
    rows = np.concatenate([np.floor(fr) for _, fr in frac.values()])
    j0 = int(max(0, rows.min()))
    j1 = int(min(lat1d.size, rows.max() + 2))
    cols = np.unique(np.concatenate([np.mod(np.floor(fc).astype(np.int64) + d, nlon)
                                     for fc, _ in frac.values() for d in (0, 1)]))
    nrow, ncol = j1 - j0, cols.size
    log(f"  background box: {nrow} x {ncol} points, {nlev_b} levels")

    names3d = ["tmp", "spfh", "ugrd", "vgrd", "dzdt", "delz"]
    if vi_cloud in ("1", "2"):
        names3d += ["clwmr", "rwmr", "icmr", "snmr", "grle"]
    if vi_cloud == "2":
        names3d += ["nccice", "nconrd"]
    tasks = [(atm, v, k, j0, j1, cols) for v in names3d for k in range(nlev_b)]
    tasks += [(atm, v, None, j0, j1, cols) for v in ("pressfc", "hgtsfc")]
    tasks += [(sfc, v, None, j0, j1, cols) for v in ("land", "sfcr", "f10m")]
    out = pool.map(bg_read_task, tasks, chunksize=1)
    raw, i = {}, 0
    for v in names3d:
        raw[v] = np.stack(out[i:i + nlev_b]).reshape(nlev_b, -1).astype(np.float64)
        i += nlev_b
    for v in ("pressfc", "hgtsfc", "land", "sfcr", "f10m"):
        raw[v] = out[i].reshape(-1).astype(np.float64)
        i += 1
    if np.median(raw["delz"]) > 0:
        sys.exit("background delz is positive; expected negative layer thickness (FV3 convention)")

    # background interfaces/levels (top -> bottom) and the restart's hybrid levels
    ps = raw["pressfc"]
    ph_b = ak_b[:, None] + bk_b[:, None] * ps[None, :]
    pf_b = 0.5 * (ph_b[:-1] + ph_b[1:])
    zi_b = np.empty_like(ph_b)
    zi_b[-1] = raw["hgtsfc"]
    zi_b[:-1] = raw["hgtsfc"][None, :] - np.cumsum(raw["delz"][::-1], axis=0)[::-1]
    ph_t = ak_h[:, None] + bk_h[:, None] * ps[None, :]
    pf_t = 0.5 * (ph_t[:-1] + ph_t[1:])
    idx_f, w_f = vinterp_setup(np.log(pf_b), np.log(pf_t))
    idx_h, w_h = vinterp_setup(np.log(ph_b), np.log(ph_t))

    fields = {}
    for v in names3d:
        if v != "delz":
            fields[v] = vinterp(raw[v], idx_f, w_f).reshape(nz, nrow, ncol)
    fields["z"] = vinterp(zi_b, idx_h, w_h).reshape(nz + 1, nrow, ncol)
    fields["pf"] = pf_t.astype(np.float32).reshape(nz, nrow, ncol)
    fields["ph"] = ph_t.astype(np.float32).reshape(nz + 1, nrow, ncol)
    for v in ("land", "sfcr", "f10m"):
        fields[v] = raw[v].astype(np.float32).reshape(nrow, ncol)

    # bilinear weights from the background box to the needed VI points
    interp = {}
    for s, (fc, fr) in frac.items():
        i0 = np.floor(fc).astype(np.int64)
        wi = fc - i0
        jr = np.clip(np.floor(fr).astype(np.int64), j0, j1 - 2)
        wj = np.clip(fr - jr, 0.0, 1.0)
        c0 = np.searchsorted(cols, np.mod(i0, nlon))
        c1 = np.searchsorted(cols, np.mod(i0 + 1, nlon))
        r0, r1 = jr - j0, jr - j0 + 1
        idx = np.stack([r0 * ncol + c0, r0 * ncol + c1, r1 * ncol + c0, r1 * ncol + c1])
        wts = np.stack([(1 - wj) * (1 - wi), (1 - wj) * wi, wj * (1 - wi), wj * wi]).astype(np.float32)
        interp[s] = (idx, wts)
    return fields, interp


def bg_slab(s, name, k=None):
    """Background field on the VI grid of storm s (MISSING where it is not needed)."""
    vg = S["vg"][s]
    out = np.full((vg["ny"], vg["nx"]), MISSING, np.float32)
    if S["bg"] is None or s not in S["bg_interp"]:
        return out
    f = S["bg"][name] if k is None else S["bg"][name][k]
    idx, w = S["bg_interp"][s]
    out[S["bg_need"][s]] = (f.reshape(-1)[idx] * w).sum(0)
    return out


def weights_task(t):
    s, nd = t
    vg = S["vg"][s]
    lon, lat = read_grid(S["files"][nd]["grid"], "T")
    return grid_weights(lon, lat, vg["glon"].astype(np.float64), vg["glat"].astype(np.float64),
                        S["relax"][s], S["points"])


def read_band(path, var, k, r0, r1):
    with nc.Dataset(path) as ds:
        ds.set_auto_mask(False)
        v = nc_var(ds, var)
        a = v[0, r0:r1, :] if k is None else v[0, k, r0:r1, :]
    return np.asarray(a, np.float32)


def band_task(t):
    path, var, k, r0, r1 = t
    return read_band(path, var, k, r0, r1)


def merge_and_write(name, pos, src_by_nd, bg_name, bg_k):
    """Merge restart slabs (per domain) into each storm's VI grid and write them."""
    for s in S["storms"]:
        dst = bg_slab(s, bg_name, bg_k)
        for nd in S["sdoms"][s]:
            wt = S["W"][s, nd]
            if wt is not None:
                merge(src_by_nd[nd], dst, wt)
            if (s, nd) in S["out"]:
                write_slab(S["out"][s, nd], S["offs"][s, nd], name, pos, dst)


def level_task(t):
    kind = t[0]
    nz = S["nz"]
    if kind == "level":                       # T, q, w, cloud fields
        _, name, kk = t
        fkey, var, bgvar = REC3D[name]
        src = {nd: read_band(S["files"][nd][fkey], var, kk, *S["band"][nd]) for nd in S["doms"]}
        merge_and_write(name, nz - 1 - kk, src, bgvar, kk)
    elif kind == "uv":                        # earth winds at cell centres
        kk = t[1]
        su, sv = {}, {}
        for nd in S["doms"]:
            with nc.Dataset(S["files"][nd]["core"]) as ds:
                ds.set_auto_mask(False)
                u = np.asarray(nc_var(ds, "u")[0, kk], np.float64)
                v = np.asarray(nc_var(ds, "v")[0, kk], np.float64)
            ue, ve = fv3uv2earth(u, v, S["C"][nd])
            r0, r1 = S["band"][nd]
            su[nd] = (0.5 * (ue[r0:r1] + ue[r0 + 1:r1 + 1])).astype(np.float32)
            sv[nd] = (0.5 * (ve[r0:r1, :-1] + ve[r0:r1, 1:])).astype(np.float32)
        merge_and_write("u", nz - 1 - kk, su, "ugrd", kk)
        merge_and_write("v", nz - 1 - kk, sv, "vgrd", kk)
    elif kind == "derived":                   # pfull, phalf, z
        _, name, kk = t
        key, nlev = {"pfull": ("pf", nz), "z": ("z", nz + 1), "phalf": ("ph", nz + 1)}[name]
        src = {nd: S["derived"][nd][key][kk] for nd in S["doms"]}
        merge_and_write(name, nlev - 1 - kk, src, key, kk)
    elif kind == "sfc":                       # land mask, roughness, f10m
        name = t[1]
        var, scale, bgvar = REC2D[name]
        src = {nd: read_band(S["files"][nd]["sfc"], var, None, *S["band"][nd]) * np.float32(scale)
               for nd in S["doms"]}
        merge_and_write(name, 0, src, bgvar, None)
    return t


def parse_args(argv=None):
    ap = argparse.ArgumentParser(description=__doc__.split("\n\n")[0])
    ap.add_argument("--in_dir", required=True, help="HAFS restart folder")
    ap.add_argument("--in_date", default=None,
                    help="restart date yyyymmddhh, e.g. 2025092918 (default: from the restart file names)")
    ap.add_argument("--bg_files", nargs="+", default=None,
                    help="GFS/GDAS netCDF history files: atm (e.g. gdas.t12z.atm.f006.nc) and sfc")
    ap.add_argument("--tc_vitals", required=True,
                    help="TC-vitals file; storms at --in_date, interpolated in time if that date has no record")
    ap.add_argument("--vi_threshold", "--vi_threashold", dest="vi_threshold", type=float, default=9.0,
                    help="skip storms with vmax (m/s) <= this (vi_min_wind_for_init), default 9")
    ap.add_argument("--vortexradius", type=int, default=40, help="VI domain size in degrees (default 40)")
    ap.add_argument("--res", type=float, default=0.02, help="VI grid spacing in degrees (default 0.02)")
    ap.add_argument("--nestdoms", type=int, default=0, help="number of nests (0: parent domain only)")
    ap.add_argument("--vi_cloud", choices=VI_CLOUD, default="0")
    ap.add_argument("--relaxzone", type=int, default=-99,
                    help="relax zone in restart grid points (default: min(30, min(dims)/10))")
    ap.add_argument("--interpolation_points", type=int, default=5)
    ap.add_argument("--out_dir", required=True)
    ap.add_argument("--nproc", type=int, default=None,
                    help="worker processes (default: SLURM_CPUS_PER_TASK or the CPUs this process may use)")
    return ap.parse_args(argv)


def main():
    run(parse_args())


def run(args, storms=None):
    """hafsvi_preproc with the parse_args() options.

    storms: None (the storms of --tc_vitals at the date, VI from domains 1 .. nestdoms+1, a file
    per domain as described above), or the storms chosen by the caller (hafsvi): dicts with id,
    name, lat, lon, vmax, line, how and doms (the domains whose restart goes into the storm's VI
    input, parent first); then only the merge of all of them is written, as
    {out_dir}/vi_inp_{res}_{id}.nc. Returns {id: path of the storm's VI input file}.
    """
    t_start = time.time()
    nproc = args.nproc or int(os.environ.get("SLURM_CPUS_PER_TASK", len(os.sched_getaffinity(0))))
    if not 3 <= args.vortexradius <= 70:
        sys.exit(f"--vortexradius {args.vortexradius} outside 3..70")

    in_date = args.in_date
    if not in_date:
        found = sorted(glob.glob(f"{args.in_dir}/*.fv_core.res.tile1.nc"))
        if not found:
            sys.exit(f"no *.fv_core.res.tile1.nc in {args.in_dir}; give --in_date")
        in_date = os.path.basename(found[0])[:11].replace(".", "")
    if not re.fullmatch(r"\d{10}", in_date):
        sys.exit(f"--in_date {in_date}: expected yyyymmddhh, e.g. 2025092918")
    date = f"{in_date[:8]}.{in_date[8:]}0000"           # restart file prefix
    doms = list(range(1, args.nestdoms + 2))
    if storms is not None:
        doms = sorted({nd for st in storms for nd in st["doms"]} | {1})
    files = {nd: domain_files(args.in_dir, date, nd) for nd in doms}
    for nd in doms:
        for k in ("grid", "atmos", "fvcore", "core", "tracer", "sfc"):
            if not os.path.exists(files[nd][k]):
                sys.exit(f"missing {files[nd][k]}")
    with nc.Dataset(files[1]["atmos"]) as ds:
        nz = ds.dimensions["pfull"].size
    res_tag = f"{args.res:.2f}".replace(".", "p")
    os.makedirs(args.out_dir, exist_ok=True)
    log(f"hafsvi_preproc: {args.in_dir} {date}, radius {args.vortexradius} deg, res {args.res}, "
        f"vi_cloud {args.vi_cloud}, {len(doms)} domain(s), {nproc} processes")

    # ---- storms
    lon_r, lat_r = read_grid(files[1]["grid"], "T")
    given = storms
    storms, vgs, vit_lines, sdoms, snames = [], {}, [], {}, {}
    for st in (given if given is not None else read_tcvitals(args.tc_vitals, in_date)):
        if given is None:
            if st["vmax"] <= args.vi_threshold:
                log(f"  skip {st['id']} {st['name']}: vmax {st['vmax']:.0f} <= {args.vi_threshold:g} m/s")
                continue
            if not inside_domain(st["lon"] % 360.0, st["lat"], lon_r, lat_r):
                log(f"  skip {st['id']} {st['name']}: centre {st['lat']:.1f}, {st['lon']:.1f} outside the restart domain")
                continue
        storms.append(st["id"])
        snames[st["id"]] = st["name"]
        sdoms[st["id"]] = list(st["doms"]) if given is not None else doms
        vit_lines.append(st["line"])
        vgs[st["id"]] = vi_grid(st["lon"], st["lat"], args.vortexradius, args.res)
        log(f"  storm {st['id']} {st['name']}: {st['lat']:.1f}, {st['lon']:.1f}, vmax {st['vmax']:.0f} m/s "
            f"({st['how']}), VI grid {vgs[st['id']]['nx']} x {vgs[st['id']]['ny']}, domains {sdoms[st['id']]}")
    vit_file = f"{args.out_dir}/tcvitals_{res_tag}.vi"
    with open(vit_file, "w") as fh:
        fh.writelines(line + "\n" for line in vit_lines)
    log(f"  wrote {vit_file}: {len(vit_lines)} storm(s)")
    if not storms:
        log("no storm for VI; nothing written")
        return {}
    ny_r, nx_r = lon_r.shape
    del lon_r, lat_r

    S.update(storms=storms, vg=vgs, files=files, doms=doms, sdoms=sdoms, nz=nz, points=args.interpolation_points,
             relax={s: args.relaxzone if args.relaxzone >= 0 else
                    min(30, int(min(nx_r, ny_r, vgs[s]["nx"], vgs[s]["ny"]) / 10)) for s in storms},
             bg=None, bg_interp={}, bg_need={})
    ctx = get_context("fork")

    # ---- weights (restart -> VI grid), one (storm, domain) per process
    t0 = time.time()
    pairs = [(s, nd) for s in storms for nd in sdoms[s]]
    with ctx.Pool(min(nproc, len(pairs))) as pool:
        wl = pool.map(weights_task, pairs, chunksize=1)
    W = {(s, nd): None for s in storms for nd in doms}
    W.update(zip(pairs, wl))
    # restart rows that any storm uses, per domain; weights re-indexed to that band
    band = {}
    for nd in doms:
        with nc.Dataset(files[nd]["core"]) as ds:
            nxd = ds["T"].shape[-1]
        rows = [W[s, nd]["src"][W[s, nd]["src"] >= 0] // nxd for s in storms if W[s, nd] is not None]
        if rows:
            r0 = int(min(r.min() for r in rows))
            r1 = int(max(r.max() for r in rows)) + 1
        else:
            r0, r1 = 0, 1
        band[nd] = (r0, r1)
        for s in storms:
            if W[s, nd] is not None:
                W[s, nd]["src"] = np.where(W[s, nd]["src"] >= 0, W[s, nd]["src"] - r0 * nxd, -1).astype(np.int32)
    log(f"weights done: {time.time() - t0:.1f}s; restart rows used: "
        f"{', '.join(f'domain {nd}: {band[nd][0]}:{band[nd][1]}' for nd in doms)}")

    # ---- VI points that need background (restart weight not 1)
    for s in storms:
        vg = vgs[s]
        need = np.ones((vg["ny"], vg["nx"]), bool)
        w = W[s, 1]
        if w is not None:
            need[w["j0"]:w["j1"], w["i0"]:w["i1"]] = w["dw"] > 0
        S["bg_need"][s] = need
    nneed = {s: int(S["bg_need"][s].sum()) for s in storms}
    log("  VI points without full restart coverage: " + ", ".join(f"{s} {n}" for s, n in nneed.items()))

    with nc.Dataset(files[1]["fvcore"]) as ds:
        ak_h = np.asarray(ds["ak"][0], np.float64)
        bk_h = np.asarray(ds["bk"][0], np.float64)

    with ctx.Pool(nproc) as pool:
        # ---- background on the restart levels, where needed
        if args.bg_files and any(nneed.values()):
            t0 = time.time()
            atm, sfc = open_background(args.bg_files)
            needs = {s: (vgs[s]["glon"][S["bg_need"][s]].astype(np.float64),
                         vgs[s]["glat"][S["bg_need"][s]].astype(np.float64)) for s in storms if nneed[s]}
            S["bg"], S["bg_interp"] = prepare_background(pool, atm, sfc, needs, ak_h, bk_h, nz,
                                                         args.vi_cloud, date)
            log(f"background done: {time.time() - t0:.1f}s")
        elif args.bg_files:
            log("background not needed: every VI point is covered by the restart")
        elif any(nneed.values()):
            log(f"WARNING: no --bg_files; VI points outside the restart get {MISSING:g}")

        # ---- pressure and height on the restart levels (cumulative sums of delp, DZ)
        t0 = time.time()
        derived = {}
        for nd in doms:
            r0, r1 = band[nd]
            core = files[nd]["core"]
            delp = np.stack(pool.map(band_task, [(core, "delp", k, r0, r1) for k in range(nz)], chunksize=1))
            dz = np.stack(pool.map(band_task, [(core, "DZ", k, r0, r1) for k in range(nz)], chunksize=1))
            phis = read_band(core, "phis", None, r0, r1)
            with nc.Dataset(files[nd]["atmos"]) as ds:
                ptop = float(ds["phalf"][0]) * 100.0          # phalf in mb
            ph = np.empty((nz + 1,) + delp.shape[1:], np.float32)
            ph[0] = ptop
            ph[1:] = ptop + np.cumsum(delp, axis=0, dtype=np.float64)
            pf = (ph[:-1] + 0.5 * delp).astype(np.float32)
            z = np.empty_like(ph)
            z[nz] = phis / np.float32(G)
            z[:nz] = z[nz] - np.cumsum(dz[::-1], axis=0, dtype=np.float64)[::-1]
            derived[nd] = dict(pf=pf, ph=ph, z=z)
            del delp, dz
        S["derived"] = derived
        log(f"pressure/height done: {time.time() - t0:.1f}s")

    # ---- output files and the remaining shared state
    S["W"] = W
    S["band"] = band
    S["C"] = {}
    for nd in doms:
        with nc.Dataset(files[nd]["grid"]) as ds:
            ds.set_auto_mask(False)
            S["C"][nd] = uv_coeff(grid_var(ds, "grid_lon"), grid_var(ds, "grid_lat"))
    S["out"], S["offs"] = {}, {}
    for s, line in zip(storms, vit_lines):
        # a file after each domain (the merge of the domains up to it), or only the last (hafsvi)
        for nd in (sdoms[s] if given is None else sdoms[s][-1:]):
            path = f"{args.out_dir}/vi_inp_{res_tag}_{s}" + (f"_nest{nd:02d}" if given is None and nd != 1 else "") \
                + ".nc"
            with nc.Dataset(files[nd]["fvcore"]) as ds:
                ak, bk = np.asarray(ds["ak"][0]), np.asarray(ds["bk"][0])
            attrs = dict(title=f"HAFS VI input of {s}", storm_id=s, storm_name=snames[s],
                         date=in_date, res=np.float32(args.res), vi_cloud=np.int32(args.vi_cloud), tcvitals=line,
                         source=os.path.abspath(args.in_dir), domains=np.int32(sdoms[s][:sdoms[s].index(nd) + 1]))
            S["out"][s, nd] = path
            S["offs"][s, nd] = create_file(path, vgs[s], nz, args.vi_cloud, ak, bk, attrs)

    # ---- merge every record, level by level, into all storms' files
    t0 = time.time()
    tasks = [("uv", k) for k in range(nz)]
    tasks += [("level", n, k) for n in REC3D if n in out_names(args.vi_cloud) for k in range(nz)]
    tasks += [("derived", "pfull", k) for k in range(nz)] + [("derived", "z", k) for k in range(nz + 1)]
    tasks += [("derived", "phalf", k) for k in range(nz + 1)]
    tasks += [("sfc", n) for n in REC2D]
    with ctx.Pool(nproc) as pool:
        for _ in pool.imap_unordered(level_task, tasks, chunksize=1):
            pass
    log(f"records done: {len(tasks)} tasks in {time.time() - t0:.1f}s")
    for path in S["out"].values():
        log(f"  wrote {path}")
    log(f"--- hafsvi_preproc completed in {time.time() - t_start:.1f}s ---")
    return {s: S["out"][s, sdoms[s][-1]] for s in storms}


if __name__ == "__main__":
    main()
