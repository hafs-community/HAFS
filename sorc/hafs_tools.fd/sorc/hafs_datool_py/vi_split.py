"""
HAFS VI split: separate the storm vortex from its environment (hafs_vi split.f90), with MPI.

authors and history:
     -- 2007, Fortran split.f90 created by Qingfu Liu (NCEP/EMC); revised by Qingfu Liu,
        Chuan-Kai Wang, JungHoon Shin (2013-2026)
     -- 202611, Python version created by Yonghui Weng (numpy + mpi4py)

Python port of hafs_tools_vi_split.x (split.f90, create_rel_domain.f90 CREAT_41X41, SEPAR.f90,
BOUND.f90, rodist.f90, amatrix.f90; the SLATEC weighted NNLS of SEPAR is scipy.optimize.nnls, the
same Lawson-Hanson problem: no equality constraints, all weights >= 0).
scipy's NNLS is kept on purpose. For a small separation circle (a weak, small storm) the SEPAR matrix is
nearly singular and many weight sets fit equally well, so scipy and SLATEC pick different ones and the
separated vortex differs from the Fortran by more than rounding (HFSM 14L 2024100518, R0 2.39 deg,
condition number 1.4e8: perturbation 2.4% rms, final vmax 19.60 vs 19.57 m/s). Larger circles agree to
float32 rounding.

    env, pert = split(inp, coarse, vitline, trak_lines, ibgs=2, iflag_cold=1, crfactor=1.0,
                      vi_cloud=2, domsize=45, rmn_guess=None)

inp, coarse: the 0.02-deg and 0.20-deg VI input (vio.ViData of vi_inp_0p02/0p20 nc); vitline: the storm's
TC-vitals line; trak_lines: trak.fnl.all lines (vi_trak.create_trak_init/guess); rmn_guess: the guess
split's mean filter radius (ibgs 1, warm start).
Returns env (vio.ViData: the environment on the hybrid levels, storm_env) and pert (vio.StormPert: the storm
perturbation on the pressure levels, its box, centres and the mean filter radius, storm_pert/storm_radius).
Arrays are (level, j, i) for the Fortran a(i, j, k). Every rank holds rows j0:j1 for the column
work (vertical interpolation) and whole 2-D fields of its block of fields for the vortex
separation (vi_io.rows_to_levels). The computation keeps the precision of split.f90 (REAL(4) arrays
float32, the other variables float64).
"""

import math
import time

import numpy as np
from scipy.optimize import nnls
from scipy.spatial import cKDTree

from . import parallel as par
from . import vi_io as vio
from .vi_io import allgather_levels, comm, levels_to_rows, rows_to_levels

f4, f8 = np.float32, np.float64
G = 9.8
GI = 1.0 / G
D608 = 0.608
GAMMA4 = f4(6.5e-3)                      # REAL(4) PARAMETER of split.f90
NMX = 24                                 # points on the separation circle (module vect)
NF = 11
IT = 24


def log(msg):
    par.log(msg)


# ---------------------------------------------------------------- vertical search
def level_count(src, tgt):
    """cnt[k] = number of levels n with src[n] >= tgt[k], per column.

    src (nz, ...) decreasing with n (pressure upward), tgt (K,) decreasing; returns int16 (K, ...).
    For monotonic columns, the Fortran search 'tgt <= src(n) and tgt > src(n+1)' finds n = cnt."""
    shp = src.shape[1:]
    s = src.reshape(src.shape[0], -1)
    neg_t = -np.asarray(tgt, src.dtype)
    kmin = np.searchsorted(neg_t, -s, side="left")           # tgt[k] <= src[n] for k >= kmin[n]
    hist = np.zeros((len(tgt) + 1, s.shape[1]), np.int16)
    cols = np.arange(s.shape[1])
    for n in range(s.shape[0]):
        hist[kmin[n], cols] += 1                               # one entry per column per n
    return np.cumsum(hist, axis=0, dtype=np.int16)[:len(tgt)].reshape((len(tgt),) + shp)


def take(a, idx):
    """a[idx[...], ...] along axis 0 for an index array of a's trailing shape."""
    return np.take_along_axis(a, idx[None].astype(np.intp), axis=0)[0]


def get_eta_level(ps, ak, bk):
    """get_eta_level (float32 as split.f90: REAL(4) arguments, single-precision log); ps (...),
    ak, bk (npz+1,) -> pf (npz, ...), ph (npz+1, ...) top to bottom."""
    ps = ps.astype(f4)
    ph = (ak.astype(f4)[:, None] + bk.astype(f4)[:, None] * ps.reshape(1, -1)).astype(f4)
    ph[0] = ak[0]
    pf = np.empty((len(ak) - 1, ph.shape[1]), f4)
    kappa = 287.05 / 1004.6
    if ak[0] > 1.0e-8:
        pf[0] = (ph[1] - ph[0]) / np.log(ph[1] / ph[0])
    else:
        pf[0] = ((ph[1] - ph[0]).astype(f8) * kappa / (kappa + 1.0)).astype(f4)
    pf[1:] = (ph[2:] - ph[1:-1]) / np.log(ph[2:] / ph[1:-1])
    return pf.reshape((len(ak) - 1,) + ps.shape), ph.reshape((len(ak),) + ps.shape)


# ---------------------------------------------------------------- tcvitals, track
def parse_tcvital(line):
    """DECVAR fields of a TC-vitals line (4-digit year): dict of the VITVAR values used."""
    buf = line.rstrip("\n").ljust(95)
    if buf[34] in "NS" and buf[36] not in "NS":          # 2-digit year: convert (HURR_MESS)
        buf = (buf[:19] + ("19" if buf[19:21] > "20" else "20") + buf[19:93]).ljust(95)
    def iv(a, b):
        try:
            return int(buf[a - 1:b])
        except ValueError:
            return 0
    v = dict(stname=buf[5:8], idate=iv(20, 27), iutc=iv(29, 32), lat=iv(34, 36) * 0.1, lon=iv(39, 42) * 0.1,
             dir=float(iv(45, 47)), spd=iv(49, 51) * 0.1, rmpsf=float(iv(63, 66)), vmax=float(iv(68, 69)),
             latns=buf[36], lonew=buf[42], line=buf)
    return v


def read_trak(lines):
    """trak.fnl.all lines (FORMAT 14x,14i5,25x,A3): [(ISTMCY1(7), ISTMCX1(7), name)]."""
    out = []
    for line in lines[:10]:
        if not line.strip():
            continue
        vals = [int(line[14 + 5 * n:19 + 5 * n]) for n in range(14)]
        out.append((np.array(vals[0::2]), np.array(vals[1::2]), line[14 + 70 + 25:14 + 70 + 25 + 3]))
    return out


# ---------------------------------------------------------------- 41x41 filters
def fk_coef():
    m = np.array([2, 3, 4, 2, 5, 6, 7, 2, 8, 9, 2])
    nf1 = NF
    m[np.arange(1, NF + 1) >= nf1] = 2
    return 0.5 / (1.0 - np.cos(2.0 * math.pi / m))


def smooth_xy(u, fk):
    """Zonal then meridional filter of hurr_move (NF1 = NF passes), u (..., JX, IX) float64."""
    def pass1d(a):                       # filter along the last axis, ends fixed
        x = a.copy()
        x[..., 1:-1] = a[..., 1:-1] + fk[0] * (a[..., :-2] + a[..., 2:] - 2.0 * a[..., 1:-1])
        for n in range(1, NF):
            y = x.copy()
            y[..., 1:-1] = x[..., 1:-1] + fk[n] * (x[..., :-2] + x[..., 2:] - 2.0 * x[..., 1:-1])
            x = y
        return x
    us = pass1d(u)
    return np.swapaxes(pass1d(np.swapaxes(us, -1, -2)), -1, -2)


# ---------------------------------------------------------------- storm centre (HURR_MESS)
def hurr_mess(itim, vit, trak, i360, glon, glat, irx, jrx):
    """Storm centre (CLON_N, CLAT_N), slon/slat of the 41x41 box, radius of the outermost closed
    isobar STRPSF (deg), vmax; glon/glat (ny, nx) of the 0.02-deg grid."""
    indx1 = itim - 2
    stm = []
    for ycy, xcx, name in trak:
        xcx = xcx.copy()
        ycy = ycy.copy()
        if i360 == 360:
            xcx = np.where((xcx > -1800) & (xcx < 0), 3600 + xcx, xcx)
        if i360 == 720:
            xcx = np.where((xcx >= -3500) & (xcx < 3500), xcx - 3600, np.where(xcx >= 3500, xcx - 7200, xcx))
        dym1 = dxm1 = dyp1 = dxp1 = 0.0
        if ycy[0] * ycy[3] != 0:
            dym1, dxm1 = (ycy[3] - ycy[0]) / 3.0, (xcx[3] - xcx[0]) / 3.0
        if ycy[3] * ycy[6] != 0:
            dyp1, dxp1 = (ycy[6] - ycy[3]) / 3.0, (xcx[6] - xcx[3]) / 3.0
        for j, fy, fx, sgn in ((1, dym1, dxm1, -2.0), (2, dym1, dxm1, -1.0), (4, dyp1, dxp1, 1.0), (5, dyp1, dxp1, 2.0)):
            if ycy[j] == 999:
                ycy[j] = int(ycy[3] + sgn * fy)
            if xcx[j] == 999:
                xcx[j] = int(xcx[3] + sgn * fx)
        stm.append(dict(name=name, ycy=ycy, xcx=xcx, cx=xcx[indx1 - 1] * 0.1, cy=ycy[indx1 - 1] * 0.1))
    stmlt = vit["lat"] * (-1.0 if vit["latns"] == "S" else 1.0)
    stmln = vit["lon"]
    if vit["lonew"] == "W" and i360 == 180:
        stmln = -stmln
    elif vit["lonew"] == "W" and i360 == 360:
        stmln = -stmln + 360
    elif vit["lonew"] == "E":
        pass
    elif i360 == 720:
        if -10.0 <= stmln <= 10.0:
            stmln = stmln - 360
    for s in stm:
        if s["name"] == vit["stname"]:
            stmlt, stmln = s["cy"], s["cx"]
            break
    onedeg = 360.0 / (2.0 * math.pi * 6.37e6)
    clat, clon = stmlt, stmln
    strpsf = vit["rmpsf"] * 1000.0 * onedeg
    pi180 = math.pi / 180.0
    fact = (float(itim) - 6.0) * 3600.0 * onedeg
    for s in stm:
        if s["name"] == vit["stname"]:
            if not np.any((s["ycy"] == 0) & (s["xcx"] == 0)):
                clon = s["cx"] + (clon - s["xcx"][3] * 0.1)
                clat = s["cy"] + (clat - s["ycy"][3] * 0.1)
            else:
                ustm = vit["spd"] * math.sin(pi180 * vit["dir"])
                vstm = vit["spd"] * math.cos(pi180 * vit["dir"])
                clon = clon + ustm * fact / math.cos(pi180 * clat)
                clat = clat + vstm * fact
            if clon < -360 and i360 != 720:
                clon += 360
            if clon > 360:
                clon -= 360
    # nearest grid point: DISTC .LE. AMN, J outer, I inner -> the last of equal minima
    d = (glat.astype(f8) - clat) ** 2 + (glon.astype(f8) - clon) ** 2
    dmin = min(500.0, float(d.min()))
    flat = np.flatnonzero(d.ravel() <= dmin)
    jc, ic = np.unravel_index(flat[-1], d.shape)
    slon = math.floor(float(glon[jc, ic]) + 0.5 - irx // 2)
    slat = math.floor(float(glat[jc, ic]) + 0.5 - jrx // 2)
    return dict(clon=clon, clat=clat, strpsf=strpsf, vmax=vit["vmax"], slon=float(slon), slat=float(slat),
                ic=ic, jc=jc, stm=stm, stname=vit["stname"], tcvt=vit["line"][:95])


# ---------------------------------------------------------------- weights to the 41x41 box
def box_neighbours(lon, lat, blon, blat, ilist, jlist, rdst1):
    """For the box points (blon[i], blat[j]) of ilist x jlist: the grid points with
    cos^2((lat+blat)/2)*(lon-blon)^2 + (lat-blat)^2 <= rdst1, in Fortran loop order (j, then i),
    and their weights exp(-dist/rdst1). Returns {(i, j): (flat indices, weights)}."""
    pi180 = math.pi / 180.0
    rd = math.sqrt(rdst1)
    latmax = min(89.0, float(np.abs(lat).max()) + 1.0)
    rad = rd / math.cos(latmax * pi180) * 1.01
    tree = cKDTree(np.column_stack([lon.ravel().astype(f8), lat.ravel().astype(f8)]))
    out = {}
    for j in jlist:
        for i in ilist:
            cand = np.array(sorted(tree.query_ball_point([float(blon[i]), float(blat[j])], rad)), np.int64)
            if cand.size == 0:
                out[i, j] = (cand, np.zeros(0))
                continue
            la, lo = lat.ravel()[cand], lon.ravel()[cand]
            cost2 = np.cos((la + blat[j]).astype(f8) * 0.5 * pi180) ** 2
            dist = cost2 * ((lo - blon[i]) ** 2).astype(f8) + ((la - blat[j]) ** 2).astype(f8)
            ok = dist <= rdst1
            out[i, j] = (cand[ok], np.exp(-dist[ok] / rdst1))
    return out


def seq_wsum(vals, w):
    """sum over the last axis in order (vals (..., n) float, w (n,)) as SDAT1=SDAT1+v*w."""
    acc = np.zeros(vals.shape[:-1])
    for n in range(vals.shape[-1]):
        acc = acc + vals[..., n].astype(f8) * w[n]
    return acc


# ---------------------------------------------------------------- CREAT_41X41
def creat_41x41(coarse, kmx, mtv6, ks850, p2, irx, jrx, slon, slat):
    """SDAT (MTV6, JRX, IRX) float32 and U850, V850 (JRX, IRX) from the coarse (0.20 deg) VI input."""
    with np.errstate(invalid="ignore", divide="ignore", over="ignore"):   # unused np.where branches
        return _creat_41x41(coarse, kmx, mtv6, ks850, p2, irx, jrx, slon, slat)


def _creat_41x41(coarse, kmx, mtv6, ks850, p2, irx, jrx, slon, slat):
    gamma = 6.5e-3                         # default real here
    coef3 = 287.05 * GI * gamma
    coef2 = 1.0 / coef3
    g = coarse.grid
    kx, ky, kz = g.nx, g.ny, g.nz
    lon1, lon2, clon3 = float(g.rot_lon1), float(g.rot_lon2), float(g.cen_lon)
    pm3, t3, q3 = coarse.full("pfull"), coarse.full("t"), coarse.full("q")
    u3, v3 = coarse.full("u"), coarse.full("v")
    z3 = coarse.full("z")
    hlon3, hlat3 = g.lon, g.lat
    vlon3, vlat3 = hlon3, hlat3
    p3 = coarse.full("phalf")
    if -10.0 <= clon3 <= 10.0:
        hlon3 = hlon3 - f4(360.0)
        vlon3 = vlon3 - f4(360.0)
    tv3 = (t3 * (1.0 + D608 * q3.astype(f8))).astype(f4)
    zm3 = ((z3[:-1] + z3[1:]).astype(f8) * 0.5 + 0.5 * tv3.astype(f8) / gamma *
           (2.0 - (p3[:-1] / pm3).astype(f8) ** coef3 - (p3[1:] / pm3).astype(f8) ** coef3)).astype(f4)
    a = gamma * zm3[0].astype(f8) / tv3[0]
    slp3 = (pm3[0] * (1.0 + a) ** coef2).astype(f4)
    cnt = level_count(pm3, p2)                  # (kmx, ky, kx)
    hp3 = np.empty((kmx, ky, kx), f4)
    wrk_u = np.empty((kmx, ky, kx), f4)
    wrk_v = np.empty((kmx, ky, kx), f4)
    wrk_t = np.empty((kmx, ky, kx), f4)
    wrk_q = np.empty((kmx, ky, kx), f4)
    dt1 = t3[0].astype(f8) - 273.15
    es = 611.2 * np.exp(17.67 * dt1 / (dt1 + 243.5))
    qs3 = 0.622 * es / (pm3[0] - 0.378 * es)
    rh3 = np.minimum(np.maximum(q3[0] / qs3, 0.0), 1.0).astype(f4)
    lnpm = np.log(pm3.astype(f8))
    for k in range(kmx):
        pk = p2[k]
        b1 = pk >= pm3[0]
        b2 = (~b1) & (pk <= pm3[kz - 1])
        n = np.clip(cnt[k].astype(np.int64) - 1, 0, kz - 2)
        hp = zm3[0].astype(f8) + tv3[0].astype(f8) / gamma * (1.0 - (pk / pm3[0]).astype(f8) ** coef3)
        hp = np.where(b2, zm3[-1].astype(f8) + tv3[-1].astype(f8) / gamma * (1.0 - (pk / pm3[-1]).astype(f8) ** coef3), hp)
        zn, tvn, pmn = take(zm3, n), take(tv3, n), take(pm3, n)
        hp3_ = zn.astype(f8) + tvn.astype(f8) / gamma * (1.0 - (pk / pmn).astype(f8) ** coef3)
        hp3[k] = np.where(b1 | b2, hp, hp3_).astype(f4)
        w = (math.log(float(pk)) - take(lnpm, n)) / (take(lnpm, n + 1) - take(lnpm, n))
        for src, dst in ((u3, wrk_u), (v3, wrk_v)):
            s0, s1 = take(src, n), take(src, n + 1)
            dst[k] = np.where(b1, src[0], np.where(b2, src[-1], (s0 + (s1 - s0) * w))).astype(f4)
        t_b1 = (t3[0] - gamma * (hp3[k] - zm3[0]).astype(f8)).astype(f4)
        dt_ = t_b1.astype(f8) - 273.15
        es_ = 611.2 * np.exp(17.67 * dt_ / (dt_ + 243.5))
        q_b1 = (rh3 * (0.622 * es_ / (float(pk) - 0.378 * es_))).astype(f4)
        t_b2 = (t3[-1] - gamma * (hp3[k] - zm3[-1]).astype(f8)).astype(f4)
        t0, t1 = take(t3, n), take(t3, n + 1)
        q0, q1 = take(q3, n), take(q3, n + 1)
        wrk_t[k] = np.where(b1, t_b1, np.where(b2, t_b2, (t0 + (t1 - t0) * w).astype(f4)))
        wrk_q[k] = np.where(b1, q_b1, np.where(b2, q3[-1], (q0 + (q1 - q0) * w).astype(f4)))
    blon = (slon + np.arange(irx)).astype(f4)
    blat = (slat + np.arange(jrx)).astype(f4)
    rdst = 5.0 * (lon2 - lon1) / float(kx - 1)
    if rdst < 0.10:
        rdst = 0.10
    rdst1 = rdst * rdst
    sdat = np.zeros((mtv6, jrx, irx), f4)
    u850 = np.zeros((jrx, irx), f4)
    v850 = np.zeros((jrx, irx), f4)
    rng_i, rng_j = range(irx), range(jrx)
    nbv = box_neighbours(vlon3, vlat3, blon, blat, rng_i, rng_j, rdst1)
    ut, vt = u3[ks850 - 1].ravel(), v3[ks850 - 1].ravel()
    wu, wv = wrk_u.reshape(kmx, -1), wrk_v.reshape(kmx, -1)
    for (i, j), (idx, w) in nbv.items():
        ws = 0.0
        for x in w:
            ws = ws + x
        if ws > 0:
            u850[j, i] = seq_wsum(ut[idx], w) / ws
            v850[j, i] = seq_wsum(vt[idx], w) / ws
        su = (seq_wsum(wu[:, idx], w) / ws).astype(f4) if ws > 0 else np.full(kmx, np.nan, f4)
        sv = (seq_wsum(wv[:, idx], w) / ws).astype(f4) if ws > 0 else np.full(kmx, np.nan, f4)
        for k in range(kmx):
            base = 4 * k + kmx + 2
            sdat[base + 2, j, i] = su[k]      # K2 = 4(K-1)+3+KMX+2 (1-based)
            sdat[base + 3, j, i] = sv[k]      # K3
            sdat[base + 0, j, i] = su[k]      # K5
            sdat[base + 1, j, i] = sv[k]      # K6
    nbh = box_neighbours(hlon3, hlat3, blon, blat, rng_i, rng_j, rdst1)
    z1, s1 = z3[0].ravel(), slp3.ravel()
    wt, wq = wrk_t.reshape(kmx, -1), wrk_q.reshape(kmx, -1)
    for (i, j), (idx, w) in nbh.items():
        ws = 0.0
        for x in w:
            ws = ws + x
        sdat[0, j, i] = seq_wsum(z1[idx], w) / ws
        sdat[1, j, i] = seq_wsum(s1[idx], w) / ws
        sdat[2:kmx + 2, j, i] = (seq_wsum(wt[:, idx], w) / ws).astype(f4)
        sdat[5 * kmx + 2:6 * kmx + 2, j, i] = (seq_wsum(wq[:, idx], w) / ws).astype(f4)
    return sdat, u850, v850


# ---------------------------------------------------------------- vortex filter radius
def twind(ud, vd, clon_new, clat_new, slon, slat, ix, jx, ir, rad):
    tw = np.zeros((IT, ir))
    for j in range(1, ir + 1):
        for i in range(1, IT + 1):
            dr = 0.1 * j
            dd = (i - 1) * 15.0 * rad
            tlon = clon_new + dr * math.cos(dd)
            tlat = clat_new + dr * math.sin(dd)
            idx = int(math.floor(tlon) - slon + 1)
            idy = int(math.floor(tlat) - slat + 1)
            if 1 <= idx < ix and 1 <= idy < jx:
                dxx = tlon - math.floor(tlon)
                dyy = tlat - math.floor(tlat)
                vals = []
                for f in (ud, vd):
                    a = lambda ii, jj: f[jj - 1, ii - 1]
                    x1 = a(idx, idy + 1) * dyy + a(idx, idy) * (1 - dyy)
                    x2 = a(idx + 1, idy + 1) * dyy + a(idx + 1, idy) * (1 - dyy)
                    y1 = a(idx + 1, idy) * dxx + a(idx, idy) * (1 - dxx)
                    y2 = a(idx + 1, idy + 1) * dxx + a(idx, idy + 1) * (1 - dxx)
                    t = (x1 * (1 - dxx) + x2 * dxx + y1 * (1 - dyy) + y2 * dyy) / 2.0
                    if i == 13:
                        t = y1
                    if i in (7, 19):
                        t = x1
                    vals.append(t)
                tw[i - 1, j - 1] = -math.sin(dd) * vals[0] + math.cos(dd) * vals[1]
    if clat_new < 0:
        tw = -tw
    return tw


def strt_pt(tw, ir):
    """STRT_PT: starting radius RMX of each direction (with the Fortran's quirks)."""
    twm = np.zeros(max(ir, 121) + 1)
    for j in range(1, ir + 1):
        tm = 0.0
        for i in range(IT):
            tm = tm + tw[i, j - 1]
        twm[j] = tm / 24.0
        if abs(twm[j]) > 1e4:
            raise RuntimeError("STRT_PT: mean tangential wind out of range")
    tmx, jmx = -100000000000.0, 0.0
    for j in range(1, ir + 1):
        if twm[j] >= tmx:
            tmx, jmx = twm[j], j * 0.1
    jxx = 15 * jmx
    ick, cnt = 1, 0.000004
    rf = None
    for k in range(int(jxx), 121):          # TWM beyond IR: 0 here (outside the Fortran array)
        if twm[k] >= 6.0 or twm[k] < 3.0:
            continue
        dvdr = (twm[k] - twm[k + 1]) / 10000.0
        if dvdr < cnt:
            ick += 1
        if ick == 3:
            rf = k * 0.1
            break
    if ick != 3:
        for ik in range(int(jxx), 121):
            if twm[ik] <= 3:
                rf = ik * 0.1
                ick = 3
                break
    if ick != 3:
        rf = 12.0
    ra = int((0.5 * jmx) * 10.0) / 10.0
    rb = int((0.75 * jmx + 0.25 * rf) * 10.0) / 10.0
    ira, irb = int(ra * 10.0 + 0.5), min(int(rb * 10.0 + 0.5), ir)   # IRB = min(.., IR) as split.f90
    rmx = np.zeros(IT)
    for i in range(IT):
        tmxx = -100000000.0
        for j in range(1, ir + 1):
            if tw[i, j - 1] >= tmxx:
                tmxx = tw[i, j - 1]
                rmx[i] = j * 0.1 * 1.1
    for i in range(IT):
        if rmx[i] > rb or rmx[i] < ra:
            rm = None
            for kk in range(ira, irb + 1):              # TMX is not updated: RM = the last one
                if tw[i, kk - 1] >= -10000000.0:
                    rm = kk * 0.1 * 1.1
            if rm is None:
                continue
            mr = int(rm * 10.0 + 0.5)
            icl = sum(1 for ll in range(mr, irb + 1) if tw[i, ll - 1] < 0.0)
            if icl == 0:
                rmx[i] = rm * 1.1
    return rmx, jmx


def filter_radius(rs, tw, ir, radi, strpsf, ibgs, iflag_cold, rmn_guess):
    """FILTER: filter radii R0 (all directions equal at the end), RF and the mean radius RMN."""
    ick, cnt = 1, 0.000004
    rf = np.zeros(IT)
    for i in range(IT):
        is_ = int(int(rs[i] * 10))
        done = False
        for k in range(is_, ir):                     # K = IS .. IR-1
            if tw[i, k - 1] >= 6.0 or tw[i, k - 1] < 3.0:
                continue
            if (tw[i, k - 1] - tw[i, k]) / 10000.0 < cnt:
                ick += 1                              # not reset between directions (as the Fortran)
            if ick == 3:
                rf[i] = k * 0.1 + 0.0000001
                done = True
                break
        if done:
            continue
        for ik in range(is_, ir + 1):
            if tw[i, ik - 1] <= 3:
                rf[i] = ik * 0.1 + 0.00000001
                done = True
                break
        if not done:
            rf[i] = radi
    rf = np.minimum(np.maximum(rf, 2.2), 1.1 * strpsf)
    rmn = 0.0
    for x in rf:
        rmn = rmn + x
    rmn = rmn / float(IT)
    rf = np.where(rf > 2.5 * rmn, 2.5 * rmn, rf)
    rf = np.where(rf < 0.4 * rmn, 0.4 * rmn, rf)
    r01 = np.empty(IT)
    r01[1:-1] = (rf[1:-1] + rf[:-2] + rf[2:]) / 3.0
    r01[0] = (rf[0] + rf[-1] + rf[1]) / 3.0
    r01[-1] = (rf[-1] + rf[-2] + rf[0]) / 3.0
    rf = r01
    r0 = 1.1 * rf
    r0 = np.minimum(r0, 1.5 * strpsf)
    r0 = np.maximum(r0, 2.5) + 0.4
    r0 = np.where(r0 > 11.0, 11.0, r0)
    rmn = 0.0
    for x in r0:
        rmn = rmn + x
    rmn = rmn / float(IT)
    rmn_hwrf = rmn
    if ibgs == 1 and iflag_cold == 0:
        if rmn_guess is None:
            raise RuntimeError("ibgs=1, iflag_cold=0 needs the guess storm_radius (fort.65)")
        rmn_hwrf = rmn_guess
    if iflag_cold != 0:
        rmn_hwrf = strpsf
    fact = rmn_hwrf / rmn
    rf, r0 = rf * fact, r0 * fact
    rmn = rmn_hwrf
    max_r0, max_rf = float(r0.max()), float(rf.max())
    if radi < 10.0:
        max_r0, max_rf = min(max_r0, radi), min(max_rf, radi)
    max_r0, max_rf = min(max_r0, 10.0), min(max_rf, 10.0)
    return np.full(IT, max_r0), np.full(IT, max_rf), rmn


# ---------------------------------------------------------------- SEPAR
def separ_setup(r0, xold, yold, xcorn, ycorn, imx, jmx):
    """rodist + amatrix + the NNLS weights of SEPAR for every box point inside the circle.
    Returns (ix, jy) 0-based point indices and the weights W (npt, NMX)."""
    pi = 4.0 * math.atan(1.0)
    xc, yc = xold - xcorn, yold - ycorn
    theta = np.arange(NMX) / float(NMX) * 2.0 * pi
    xvect = r0 * np.cos(theta) + xc
    yvect = r0 * np.sin(theta) + yc
    capd2 = 2.25 * 2.25
    a = np.exp(-((xvect[:, None] - xvect[None, :]) ** 2 + (yvect[:, None] - yvect[None, :]) ** 2) / capd2)
    ro = float(np.max(r0))
    is_, ie = int((xc - ro)) + 1, int((xc + ro) + 1.0)
    js, je = int((yc - ro)) + 1, int((yc + ro) + 1.0)
    pts, wts, nout = [], [], 0
    for ix in range(is_, ie + 1):
        for jy in range(js, je + 1):
            x, y = float(ix) - 1.0, float(jy) - 1.0
            delx, dely = x - xc, y - yc
            dr = math.sqrt(delx ** 2 + dely ** 2)
            if dr > ro:
                continue
            th = 0.0
            if delx != 0.0:
                th = math.atan(dely / delx)
            if delx == 0.0 and dely < 0.0:
                th = 270.0 * pi / 180.0
            if delx == 0.0 and dely > 0.0:
                th = 90.0 * pi / 180.0
            if delx < 0.0:
                th += pi
            if th < 0.0:
                th += 2.0 * pi
            n1 = int(th * NMX / (2.0 * pi))
            n2 = n1 + 2
            if n2 > NMX:
                n2 -= NMX
            delth = th - 2.0 * pi * float(n1) / float(NMX)
            rloc = delth * float(NMX) / (2.0 * pi) * (r0[n2 - 1] - r0[n1]) + r0[n1]
            if dr > rloc:
                continue
            if not (1 <= ix <= imx and 1 <= jy <= jmx):
                nout += 1                             # not in the box: nothing to separate there
                continue
            b = np.exp(-((x - xvect) ** 2 + (y - yvect) ** 2) / capd2)
            # maxiter: scipy < 1.12 (Fortran nnls.f) stops at 3*NMX = 72 iterations and raises "too many
            # iterations" for small circles (R0 ~3 deg, cond ~1e6, WCOSS2 scipy 1.6.2); 96 were enough there
            w, _ = nnls(a, b, maxiter=50 * NMX)  # not WNNLS: may differ from the Fortran when a is nearly singular
            pts.append((ix - 1, jy - 1))
            wts.append(w)
    if nout:
        log(f"  WARNING: SEPAR: {nout} points of the filter circle (R0 {ro:.2f}) outside the {imx}x{jmx} box skipped")
    return np.array(pts, np.int64).reshape(-1, 2), np.array(wts).reshape(-1, NMX), (xc, yc, ro)


def bound(xf, r0, xc, yc):
    """BOUND: the field (..., JMX, IMX) at the NMX circle points, bilinear.

    Points outside the IMX x JMX box count as 0, as in the Fortran, whose XF is a static 41x41 array of which
    SEPAR fills only IMX x JMX (11x11 for domsize 15): the circle leaves the box when the model centre is far
    from the TC-vitals centre the box is built on (98L 2025102018 FGAT 09: 1.4 deg, R0 3.43 deg)."""
    pi = 4.0 * math.atan(1.0)
    jmx, imx = xf.shape[-2:]
    zero = np.zeros(xf.shape[:-2])
    out = []
    for i in range(NMX):
        th = 2.0 * pi * float(i) / float(NMX)
        x = r0[i] * math.cos(th) + xc + 1.0
        y = r0[i] * math.sin(th) + yc + 1.0
        ix, iy = int(x), int(y)
        p, q = x - ix, y - iy
        f = lambda ii, jj: xf[..., jj - 1, ii - 1] if 1 <= ii <= imx and 1 <= jj <= jmx else zero
        out.append((1.0 - p) * (1.0 - q) * f(ix, iy) + (1.0 - p) * q * f(ix, iy + 1)
                   + (1.0 - q) * p * f(ix + 1, iy) + p * q * f(ix + 1, iy + 1))
    return np.stack(out, axis=-1)


# ---------------------------------------------------------------- split
def split(inp, coarse, vitline, trak_lines, ibgs, iflag_cold, crfactor=1.0, vi_cloud=0, domsize=45,
          rmn_guess=None, itim=6):
    """Separate the vortex of the VI input inp (vi_io.ViData); returns (env, pert), see the module doc."""
    t_start = time.time()
    c = comm()
    rank, nproc = c.Get_rank(), c.Get_size()
    ivi_cloud, idomsize = int(vi_cloud), int(domsize)
    ix, ir, radi = {45: (41, 120, 10.0), 25: (21, 80, 8.0), 15: (11, 50, 4.3)}[idomsize]
    jx = ix
    vit = parse_tcvital(vitline)
    trak = read_trak(trak_lines)

    # ---- storm centre from tcvitals (main program)
    clat_vit = int(vitline[33:36]) * 0.1
    clon_vit = int(vitline[37:42]) * 0.1
    sn, ew = vitline[36], vitline[42]
    if sn == "S":
        clat_vit = -clat_vit
    if ew == "W":
        clon_vit = -clon_vit
    if clon_vit < -180:
        clon_vit += 360.0
        ew = "E"
    i360 = 180 if ew == "W" else 360
    if -10.0 <= clon_vit <= 10.0:
        i360 = 720

    # ---- the 0.02-deg VI input: rows of this rank
    g = inp.grid
    nx, ny, nz = g.nx, g.ny, g.nz
    kmx = 2 * nz + 1 if nz <= 60 else 121
    rows = inp.rows
    j0, j1, nr = rows.j0, rows.j1, rows.nr
    log(f"vi_split: {nx}x{ny}x{nz}, KMX {kmx}, I360 {i360}, domain {idomsize} (box {ix}x{jx}), {nproc} ranks")
    central_lon = float(g.cen_lon)
    hdr_lon = f4(central_lon)
    pm1, t1, q1 = inp["pfull"], inp["t"], inp["q"]
    u1, v1, dzdt = inp["u"], inp["v"], inp["w"]
    z1, p1 = inp["z"].copy(), inp["phalf"].copy()
    hlon, hlat = g.lon.copy(), g.lat
    vlon, vlat = g.lon.copy(), g.lat
    eta1, eta2 = g.ak, g.bk
    clouds = {nm: inp[nm.lower()] for nm in ["QC", "QR", "QI", "QS", "QG", "NCI", "NCR"][:len(vio.cloud_names(ivi_cloud))]}
    if central_lon < -180:
        central_lon += 360.0
        hdr_lon = f4(central_lon)
    pm0, t0 = pm1.copy(), t1.copy()
    if i360 == 360:
        hlon = np.where(hlon < 0, hlon + f4(360.0), hlon)
        vlon = np.where(vlon < 0, vlon + f4(360.0), vlon)
    if i360 == 720:
        central_lon -= 360.0
        hdr_lon = f4(central_lon)
        hlon = hlon - f4(360.0)
        vlon = vlon - f4(360.0)
    glon, glat = hlon, hlat
    log(f"  input: {time.time() - t_start:.1f}s")

    # ---- level nearest 0.85 of the surface pressure at the domain centre
    ict1, jct1 = 1 + (nx - 1) // 2, 1 + (ny - 1) // 2
    own = rows.owner(jct1 - 1)
    col = p1[:, jct1 - 1 - j0, ict1 - 1].copy() if rank == own else np.empty(nz + 1, f4)
    c.Bcast(col, root=own)
    sdt, ks850 = 1.0e20, 1
    for k in range(nz):
        sdif = abs(float(col[k] / col[0]) - 0.85)
        if sdif < sdt:
            ks850, sdt = k + 1, sdif
    us850 = rows.gather2d(u1[ks850 - 1])
    vs850 = rows.gather2d(v1[ks850 - 1])

    tv1 = (t1 * (1.0 + D608 * q1.astype(f8))).astype(f4)
    coef3 = 287.05 * GI * f8(GAMMA4)
    coef2 = 1.0 / coef3
    zm1 = ((z1[:-1] + z1[1:]).astype(f8) * 0.5 + 0.5 * tv1.astype(f8) / f8(GAMMA4) *
           (2.0 - (p1[:-1] / pm1).astype(f8) ** coef3 - (p1[1:] / pm1).astype(f8) ** coef3)).astype(f4)
    pmv1 = pm1                                     # PMV1=PM1 (the original pressures)

    # ---- P2 levels from the maximum surface pressure (first maximum, J outer, I inner)
    loc = p1[0]
    if nr:
        m = float(loc.max())
        fl = int(np.flatnonzero(loc.ravel() == loc.max())[0])
        cand = (m, j0 + fl // nx, fl % nx)
    else:
        cand = (-1.0, ny, nx)
    allc = c.allgather(cand)
    psfx = max(x[0] for x in allc)
    jpx, ipx = min((x[1], x[2]) for x in allc if x[0] == psfx)
    own = rows.owner(jpx)
    colp = np.concatenate([p1[:, jpx - j0, ipx], pm1[:, jpx - j0, ipx]]) if rank == own else np.empty(2 * nz + 1, f4)
    c.Bcast(colp, root=own)
    p1c, pm1c = colp[:nz + 1], colp[nz + 1:]
    p2 = np.empty(kmx, f4)
    kk = 0
    for k in range(1, kmx - nz):
        p2[2 * k - 2] = p1c[k - 1]
        p2[2 * k - 1] = pm1c[k - 1]
        kk = 2 * k
    for k in range(kmx - nz, nz + 2):
        kk += 1
        p2[kk - 1] = p1c[k - 1]

    # ---- heights, T, q, u, v on the P2 levels (rows)
    t_c = time.time()
    cnt = level_count(pm1, p2)                       # (kmx, nr, nx)
    lnpm = np.log(pm1.astype(f8))
    hp = np.empty((kmx, nr, nx), f4)
    t2 = np.empty((kmx, nr, nx), f4)
    q2 = np.empty((kmx, nr, nx), f4)
    u2 = np.empty((kmx, nr, nx), f4)
    v2 = np.empty((kmx, nr, nx), f4)
    dt1 = t1[0].astype(f8) - 273.15
    es = 611.2 * np.exp(17.67 * dt1 / (dt1 + 243.5))
    rh = np.minimum(np.maximum(q1[0] / (0.622 * es / (pm1[0] - 0.378 * es)), 0.0), 1.0).astype(f4)
    g8 = f8(GAMMA4)
    for k in range(kmx):
        pk = p2[k]
        b1 = pk >= pm1[0]
        b2 = (~b1) & (pk <= pm1[nz - 1])
        n = np.clip(cnt[k].astype(np.int64) - 1, 0, nz - 2)
        # TV1/GAMMA: REAL(4) / REAL(4) PARAMETER, single precision
        h_b1 = zm1[0] + (tv1[0] / GAMMA4).astype(f8) * (1.0 - (pk / pm1[0]).astype(f8) ** coef3)
        h_b2 = zm1[-1] + (tv1[-1] / GAMMA4).astype(f8) * (1.0 - (pk / pm1[-1]).astype(f8) ** coef3)
        h_b3 = take(zm1, n) + (take(tv1, n) / GAMMA4).astype(f8) * (1.0 - (pk / take(pm1, n)).astype(f8) ** coef3)
        hp[k] = np.where(b1, h_b1, np.where(b2, h_b2, h_b3)).astype(f4)
        w = (math.log(float(pk)) - take(lnpm, n)) / (take(lnpm, n + 1) - take(lnpm, n))
        tb1 = (t1[0] - GAMMA4 * (hp[k] - zm1[0])).astype(f4)
        dtk = tb1.astype(f8) - 273.15
        esk = 611.2 * np.exp(17.67 * dtk / (dtk + 243.5))
        qb1 = (rh * (0.622 * esk / (float(pk) - 0.378 * esk))).astype(f4)
        tb2 = (t1[-1] - GAMMA4 * (hp[k] - zm1[-1])).astype(f4)
        a0, a1 = take(t1, n), take(t1, n + 1)
        t2[k] = np.where(b1, tb1, np.where(b2, tb2, (a0 + (a1 - a0) * w).astype(f4)))
        a0, a1 = take(q1, n), take(q1, n + 1)
        q2[k] = np.where(b1, qb1, np.where(b2, q1[-1], (a0 + (a1 - a0) * w).astype(f4)))
        for src, dst in ((u1, u2), (v1, v2)):
            a0, a1 = take(src, n), take(src, n + 1)
            dst[k] = np.where(b1, src[0], np.where(b2, src[-1], (a0 + (a1 - a0) * w).astype(f4)))
    uvtq = [u2.copy(), v2.copy(), t2.copy(), q2.copy()]
    zsfc = z1[0].astype(f8)
    tsfc = (tv1[0] + GAMMA4 * (zm1[0] - z1[0])).astype(f4).astype(f8)
    a = (g8 * zsfc) / tsfc
    slp = (p1[0] * (1.0 + a) ** coef2).astype(f4)
    z2 = z1[0].copy()
    log(f"  P levels: {time.time() - t_c:.1f}s")

    # ---- storm centre and the 41x41 box (HURR_MESS)
    hm = hurr_mess(itim, vit, trak, i360, glon, glat, ix, jx)
    slon, slat = hm["slon"], hm["slat"]
    log(f"  centre {hm['clon']:.2f} {hm['clat']:.2f}, box corner {slon} {slat}, STRPSF {hm['strpsf']:.3f} deg")

    # ---- wrf_move: the fields on the 41x41 box (SDAT)
    t_c = time.time()
    mtv4, mtv6 = 4 * kmx + 2, 6 * kmx + 2
    xlon1, xlat1, xlon, xlat = hlon, hlat, vlon, vlat
    blon = (slon + np.arange(ix)).astype(f4)
    blat = (slat + np.arange(jx)).astype(f4)
    inx, jnx = nx, ny
    xb1 = xlon1[0, 0]
    xb2 = xlon1[0, inx - 2]
    for j in range(0, jnx, 2):
        xb1 = max(xb1, xlon1[j, 0]) if xb1 < xlon1[j, 0] else xb1
        xb2 = xlon1[j, inx - 2] if xb2 > xlon1[j, inx - 2] else xb2
    yb1, yb2 = xlat1[1, 0], xlat1[jnx - 2, 0]
    for i in range(inx):
        yb1 = xlat1[1, i] if yb1 < xlat1[1, i] else yb1
        yb2 = xlat1[jnx - 2, i] if yb2 > xlat1[jnx - 2, i] else yb2
    xb1, xb2 = f4(xb1 + 0.25), f4(xb2 - 0.25)
    yb1, yb2 = f4(yb1 + 0.25), f4(yb2 - 0.25)
    sdat = np.zeros((mtv6, jx, ix), f4)
    u850 = np.zeros((jx, ix), f4)
    v850 = np.zeros((jx, ix), f4)
    if blon[0] < xb1 or blon[-1] > xb2 or blat[0] < yb1 or blat[-1] > yb2:
        sdat, u850, v850 = creat_41x41(coarse, kmx, mtv6, ks850, p2, ix, jx, slon, slat)
        ist, ied = (8, 33) if idomsize == 45 else (1, ix)
        log("  using outer nest data (CREAT_41X41)")
    else:
        ist, ied = 1, ix
    jst, jed = ist, ied
    rdst = 0.05 * crfactor
    rdst1 = rdst * rdst
    ilist, jlist = range(ist - 1, ied), range(jst - 1, jed)
    nbv = box_neighbours(xlon, xlat, blon, blat, ilist, jlist, rdst1)
    nbh = box_neighbours(xlon1, xlat1, blon, blat, ilist, jlist, rdst1)
    if max(len(v[0]) for v in nbv.values()) > 450 or max(len(v[0]) for v in nbh.values()) > 450:
        raise RuntimeError("wrf_move: more than 450 grid points in a box cell (STOP 12)")
    nsum_v = {key: len(v[0]) for key, v in nbv.items()}
    nsum_h = {key: (len(v[0]) if len(v[0]) else nsum_v[key]) for key, v in nbh.items()}
    if not any(n > 5 for n in nsum_v.values()):
        raise RuntimeError("wrf_move: increase RDST1")

    def gather_points(fields, idx):
        """Values of the 3-D/2-D row fields at global flat indices idx, on every rank: (nlev, npt)."""
        jj, ii = np.divmod(idx, nx)
        mine = (jj >= j0) & (jj < j1)
        loc_vals = np.concatenate([f.reshape(-1, nr, nx)[:, jj[mine] - j0, ii[mine]] for f in fields], axis=0)
        parts = c.allgather((np.flatnonzero(mine), loc_vals))
        nlev = sum(f.reshape(-1, nr, nx).shape[0] for f in fields)
        vals = np.empty((nlev, idx.size), f4)
        for pos, v in parts:
            vals[:, pos] = v
        return vals

    allv = np.unique(np.concatenate([v[0] for v in nbv.values()]))
    allh = np.unique(np.concatenate([v[0] for v in nbh.values()]))
    vv = gather_points([u2, v2], allv)                 # (2*kmx, npt)
    vh = gather_points([z2[None], slp[None], t2, q2], allh)
    usv, vsv = us850.ravel()[allv], vs850.ravel()[allv]
    for (i, j), (idx, w) in nbv.items():
        if len(idx) <= 5:
            continue
        ws = 0.0
        for x in w:
            ws = ws + x
        p = np.searchsorted(allv, idx)
        u850[j, i] = seq_wsum(usv[p], w) / ws
        v850[j, i] = seq_wsum(vsv[p], w) / ws
        su = (seq_wsum(vv[:kmx][:, p], w) / ws).astype(f4)
        sv = (seq_wsum(vv[kmx:][:, p], w) / ws).astype(f4)
        for k in range(kmx):
            base = 4 * k + kmx + 2
            sdat[base + 2, j, i] = su[k]
            sdat[base + 3, j, i] = sv[k]
            sdat[base + 0, j, i] = su[k]
            sdat[base + 1, j, i] = sv[k]
    for (i, j), (idx, w) in nbh.items():
        if nsum_h[i, j] <= 5:
            continue
        ws = 0.0
        for x in w:
            ws = ws + x
        p = np.searchsorted(allh, idx)
        sdat[0, j, i] = seq_wsum(vh[0][p], w) / ws
        sdat[1, j, i] = seq_wsum(vh[1][p], w) / ws
        sdat[2:kmx + 2, j, i] = (seq_wsum(vh[2:kmx + 2][:, p], w) / ws).astype(f4)
        sdat[5 * kmx + 2:6 * kmx + 2, j, i] = (seq_wsum(vh[kmx + 2:][:, p], w) / ws).astype(f4)
    log(f"  41x41 box: {time.time() - t_c:.1f}s")

    # ---- hurr_move: filter radius
    t_c = time.time()
    pi = math.asin(1.0) * 2
    rad = pi / 180.0
    fk = fk_coef()
    clon_nhc, clat_nhc = hm["clon"], hm["clat"]
    indx1 = itim - 2
    stmcx, stmcy, chek_ok = None, None, False
    for ycy, xcx, name in trak:
        cx = xcx[indx1 - 1] * 0.1
        if i360 == 360 and xcx[indx1 - 1] < 0:
            cx = xcx[indx1 - 1] * 0.1 + 360
        if i360 == 720:
            if -350.0 <= cx < 350.0:
                cx -= 360.0
            elif cx >= 350.0:
                cx -= 720.0
        if name == hm["stname"]:
            stmcx, stmcy = cx, ycy[indx1 - 1] * 0.1
            chek_ok = not np.any((ycy == 0) & (xcx == 0))
            break
    clon_tim = stmcx if stmcx is not None else 0.0
    clat_tim = stmcy if stmcy is not None else 0.0
    if chek_ok and abs(clon_tim) < 359.5:
        clon_new, clat_new = clon_tim, clat_tim
    else:
        clon_new, clat_new = clon_nhc, clat_nhc
    uu, vv8 = u850.astype(f8), v850.astype(f8)
    ud = uu - smooth_xy(uu, fk)
    vd = vv8 - smooth_xy(vv8, fk)
    tw = twind(ud, vd, clon_new, clat_new, slon, slat, ix, jx, ir, rad)
    rs, _ = strt_pt(tw, ir)
    r0, rf, rmn = filter_radius(rs, tw, ir, radi, hm["strpsf"], ibgs, iflag_cold,
                                rmn_guess if (ibgs == 1 and iflag_cold == 0) else None)
    log(f"  filter radius R0 {r0[0]:.4f} RF {rf[0]:.4f}, mean radius {rmn:.6f}")
    amdx, amdy = clon_nhc - clon_new, clat_nhc - clat_new
    if rank == 0:
        tc32 = hm["tcvt"][:32]
        txt = (f"\n STORM NAME: {tc32}\n  OBSERVED CENTER POSITION:     {clon_nhc:10.2f}{clat_nhc:10.2f}\n"
               f"  MODEL CENTER POSITION :       {clon_new:10.2f}{clat_new:10.2f}\n"
               f"  MODEL CENTER POSITION (TIM):  {clon_tim:10.2f}{clat_tim:10.2f}\n"
               f"  RELOCATION DISTANCE (DEGREE): {amdx:10.2f}{amdy:10.2f}{math.sqrt(amdx * amdx + amdy * amdy):10.2f}\n")
        i4 = lambda x: f"{x:4d}" if len(f"{x:d}") <= 4 else "****"
        for ycy, xcx, name in trak:                 # the track as read (not the HURR_MESS copies)
            if name == hm["stname"]:
                bog = np.any((ycy == 0) & (xcx == 0))
                txt += f"\n  STORM: {tc32}" + (" " * 10 + " is bogused\n" if bog else "\n")
                txt += "\n  TRACKER OUTPUT: " + "".join(i4(a) + i4(b) for a, b in zip(ycy, xcx)) \
                       + " " * 5 + name + "\n"
        log("  relocation:" + txt.rstrip().replace("\n", "\n  "))

    # ---- KNHC, MNHC: the V-grid cell of the observed centre (last match, I outer, J inner)
    gl, ga = xlon, xlat
    m = ((clat_nhc >= ga[:-1, :-1]) & (clat_nhc < ga[1:, :-1]) &
         (clon_nhc >= gl[:-1, :-1]) & (clon_nhc < gl[:-1, 1:]))
    if not m.any():
        raise RuntimeError("could not find the grid cell of the observed centre")
    jj, ii = np.nonzero(m)
    sel = np.lexsort((jj, ii))[-1]
    knhc, mnhc = ii[sel] + 1, jj[sel] + 1
    if knhc - 7 <= 1 or knhc + 7 >= nx or mnhc - 7 <= 1 or mnhc + 7 >= ny:
        raise RuntimeError("NHC grid point within 8 points of the edge (STOP 49)")

    # ---- points inside the filter domain: V grid (IB, IB5, IB6) and T grid (IBH)
    def in_domain(lo, la):
        a_ = lo.astype(f8) - clon_new
        b_ = la.astype(f8) - clat_new
        r = np.sqrt(a_ ** 2.0 + b_ ** 2.0)
        with np.errstate(invalid="ignore", divide="ignore"):
            th = np.arccos(a_ / r) / rad
        th = np.where(b_ < 0.0, 360 - th, th)
        ic = np.where((th <= 7.5) | (th > 352.5), 1, np.ceil((th - 7.5) / 15.0).astype(np.int64) + 1)
        ic = np.clip(ic, 1, 24)
        r0c = r0[ic - 1]
        return r, r0c
    r_v, r0_v = in_domain(gl, ga)
    ib = (r_v == 0.0) | (r_v < r0_v)
    ib5 = (r_v < r0_v) & (r_v > r0_v - 0.8)
    ib6 = (r_v < r0_v) & (r_v > r0_v - 0.2)
    wt2 = np.minimum(1.0, (r0_v - r_v) / 0.8)
    rrij = np.where(ib5, wt2 * wt2 * (3.0 - 2.0 * wt2), 0.0)
    r_h, r0_h = in_domain(xlon1, xlat1)
    ibh = (r_h == 0.0) | (r_h < r0_h)
    jw, iw = np.nonzero(ib)
    iwmax1, iwmin1 = int(iw.max()) + 1 + 4, int(iw.min()) + 1 - 4
    jwmax1, jwmin1 = int(jw.max()) + 1 + 4, int(jw.min()) + 1 - 4

    # ---- SEPAR weights (the same for every field)
    pts, wsep, (xc, yc, ro) = separ_setup(r0, clon_new, clat_new, slon, slat, ix, jx)
    log(f"  hurr_move setup: {time.time() - t_c:.1f}s ({len(pts)} SEPAR points, {int(ib.sum())} V points, "
        f"{int(ibh.sum())} T points)")

    # ---- the fields to separate: HDATN (MTV4) by fields over the ranks
    t_c = time.time()
    hd = np.empty((mtv4, nr, nx), f4)
    hd[0], hd[1], hd[2:kmx + 2] = z2, slp, t2
    hd[kmx + 2:3 * kmx + 2:2] = u2
    hd[kmx + 3:3 * kmx + 2:2] = v2
    hd[3 * kmx + 2:] = q2
    del t2, q2, u2, v2
    hdl, (fa, fb) = rows_to_levels(rows, hd)         # my fields (fa..fb-1: ISE-1)
    del hd
    # ISE -> IV (SDAT index), 1-based
    kdiv1, kq1 = 2 + kmx, 2 + kmx + 4 * kmx
    ise_iv = {}
    ise = 1
    for iv in range(1, mtv6 + 1):
        irem = (iv - kdiv1) % 4 if kdiv1 < iv <= kq1 else -22
        if (2 <= iv <= kdiv1) or iv > kq1 or irem in (1, 2):
            ise += 1
            ise_iv[ise] = iv
    # filter, separation and the interpolation back to the grid, field by field
    env = {}
    ib_j, ib_i = np.nonzero(ib)
    ibh_j, ibh_i = np.nonzero(ibh)
    alon0, alat0 = slon, slat
    def to_grid(dky, lo, la):
        jcell = np.floor(la.astype(f8) - alat0).astype(np.int64)
        icell = np.floor(lo.astype(f8) - alon0).astype(np.int64)
        ok = (jcell >= 0) & (jcell < jx - 1) & (icell >= 0) & (icell < ix - 1)
        c1 = lo.astype(f8) - (alon0 + icell)
        c2 = la.astype(f8) - (alat0 + jcell)
        c3 = (1.0 - c1) * (1.0 - c2)
        jc_, ic_ = np.clip(jcell, 0, jx - 2), np.clip(icell, 0, ix - 2)
        val = (c3 * dky[jc_, ic_] + c1 * (1.0 - c2) * dky[jc_, ic_ + 1] + c1 * c2 * dky[jc_ + 1, ic_ + 1]
               + (1.0 - c1) * c2 * dky[jc_ + 1, ic_])
        return ok, val
    ib6_j, ib6_i = np.nonzero(ib6)
    ib5_j, ib5_i = np.nonzero(ib5)
    for f in range(fa, fb):
        ise = f + 1
        if ise < 2:
            continue
        u = sdat[ise_iv[ise] - 1].astype(f8)
        us = smooth_xy(u, fk)
        dky = u - us
        dkm = dky.copy()
        xr = bound(dky, r0, xc, yc)
        temp = np.zeros(len(pts))
        for ip in range(NMX):
            temp = temp + wsep[:, ip] * xr[ip]
        dkm[pts[:, 1], pts[:, 0]] = temp
        dky = dkm + us
        dky1 = hdl[f - fa].astype(f8)
        if kmx + 2 < ise <= 3 * kmx + 2:             # wind: V points
            ok, val = to_grid(dky, gl[ib_j, ib_i], ga[ib_j, ib_i])
            dky1[ib_j[ok], ib_i[ok]] = val[ok]
        else:
            ok, val = to_grid(dky, xlon1[ibh_j, ibh_i], xlat1[ibh_j, ibh_i])
            dky1[ibh_j[ok], ibh_i[ok]] = val[ok]
        dkm1 = dky1.copy()
        jw_, iw_ = ib6_j, ib6_i
        odd = ((jw_ + 1) % 2) != 0
        a_ = np.where(odd, dky1[jw_, iw_] + dky1[jw_ - 1, iw_] + dky1[jw_ + 1, iw_] + dky1[jw_ - 1, iw_ + 1] + dky1[jw_ + 1, iw_ + 1],
                      dky1[jw_ - 1, iw_ - 1] + dky1[jw_ + 1, iw_ - 1] + dky1[jw_ - 1, iw_] + dky1[jw_ + 1, iw_] + dky1[jw_, iw_])
        dkm1[jw_, iw_] = 0.2 * a_
        dky1 = dkm1
        dky1[ib5_j, ib5_i] = dkm1[ib5_j, ib5_i] * rrij[ib5_j, ib5_i] + hdl[f - fa][ib5_j, ib5_i] * (1.0 - rrij[ib5_j, ib5_i])
        env[ise] = dky1
    log(f"  separation of {fb - fa} fields: {time.time() - t_c:.1f}s")

    # ---- the storm perturbation (full - environment) in the box, the environment back to the fields
    bj, bi = slice(jwmin1 - 1, jwmax1), slice(iwmin1 - 1, iwmax1)
    mine = []
    for f in range(max(fa, 1), fb):                   # ISE 2 .. MTV4 (ISE 1, the surface height, is kept)
        datg = env[f + 1]
        mine.append((hdl[f - fa].astype(f8) - datg)[bj, bi].astype(f4))
        hdl[f - fa] = datg.astype(f4)
    del env
    nfp = mtv4 - 1
    box = allgather_levels(np.stack(mine) if mine else np.empty((0, jwmax1 - jwmin1 + 1, iwmax1 - iwmin1 + 1), f4),
                           nfp)                       # (ISE 2 .. MTV4, by, bx) on every rank
    del mine
    hd = levels_to_rows(rows, hdl, mtv4)
    del hdl
    z2, slp, t2 = hd[0], hd[1], hd[2:kmx + 2]
    u2, v2, q2 = hd[kmx + 2:3 * kmx + 2:2], hd[kmx + 3:3 * kmx + 2:2], hd[3 * kmx + 2:]
    pert = vio.StormPert(name=hm["stname"], pcst=p2, clon_new=clon_new, clat_new=clat_new, clon_nhc=clon_nhc,
                         clat_nhc=clat_nhc, box=(iwmin1 - 1, iwmax1 - 1, jwmin1 - 1, jwmax1 - 1),
                         slp=box[0], t=box[1:kmx + 1], u=box[kmx + 1:3 * kmx + 1:2], v=box[kmx + 2:3 * kmx + 1:2],
                         q=box[3 * kmx + 1:], slp_env=rows.gather2d(slp), t_env=t2.copy(), rmn=rmn)
    del box
    log(f"  storm perturbation: box i {iwmin1}:{iwmax1} j {jwmin1}:{jwmax1}, {time.time() - t_start:.1f}s")

    # ---- back to the hybrid levels (rows)
    t_c = time.time()
    tsfc = (t2[0] * (1.0 + D608 * q2[0].astype(f8)))
    a = (g8 * z1[0].astype(f8)) / tsfc
    p1[0] = (slp * (1.0 - a) ** coef2).astype(f4)
    pd = p1[0].copy()
    pf, ph = get_eta_level(pd, eta1, eta2)
    pm1 = pf[::-1].copy()
    p1 = ph[::-1].copy()
    lnp = np.log(p1.astype(f8))
    for l in range(1, nz + 1):
        z1[l] = (z1[l - 1] + t1[l - 1] * (q1[l - 1] * 0.608 + 1.0) * 287.04 * (lnp[l - 1] - lnp[l]) / G).astype(f4)
    duvtq = [u2 - uvtq[0], v2 - uvtq[1], t2 - uvtq[2], q2 - uvtq[3]]
    del uvtq
    lnp2 = np.log(p2.astype(f8))
    def back(field, d, levs):
        """field += d interpolated from the P2 levels to the pressures levs (nz, nr, nx)."""
        out_ = np.empty_like(field)
        for n in range(nz):
            pn = levs[n]
            b1 = pn >= p2[0]
            b2 = (~b1) & (pn <= p2[kmx - 1])
            k = np.clip(np.searchsorted(-p2, -pn, side="right") - 1, 0, kmx - 2)
            w = (np.log(pn.astype(f8)) - lnp2[k]) / (lnp2[k + 1] - lnp2[k])
            d0, d1 = take(d, k), take(d, k + 1)
            v3 = (field[n] + d0) + (d1 - d0) * w
            out_[n] = np.where(b1, field[n] + d[0], np.where(b2, field[n] + d[-1], v3)).astype(f4)
        return out_
    t1n = back(t1, duvtq[2], pm1)
    q1n = back(q1, duvtq[3], pm1)
    u1 = back(u1, duvtq[0], pmv1)
    v1 = back(v1, duvtq[1], pmv1)
    del duvtq
    t1, q1 = t1n, q1n
    dzdt2 = dzdt
    out_clouds = dict(clouds)
    if ivi_cloud >= 1:
        icen, jcen = (nx + 1) // 2, (ny + 1) // 2
        ja, jb = max(jcen - 251, j0), min(jcen + 250, j1)
        ia, ib_ = icen - 251, icen + 250
        out_clouds = {k_: v_.copy() for k_, v_ in clouds.items()}
        dzdt2 = dzdt.copy()
        if jb > ja:
            sl = (slice(None), slice(ja - j0, jb - j0), slice(ia, ib_))
            itag = np.any(np.abs(t1[sl] - t0[sl]) != 0.0, axis=0)
            pm1b, pm0b = pm1[sl], pm0[sl]
            lnp0 = np.log(pm0b.astype(f8))
            names = ["QC", "QR", "QS", "QG", "QI"] + (["NCI", "NCR"] if ivi_cloud == 2 else [])
            srcs = {nm: clouds[nm][sl] for nm in names}
            srcs["DZDT"] = dzdt[sl]
            for n in range(nz):
                pn = pm1b[n]
                b1 = pn >= pm0b[0]
                b2 = (~b1) & (pn <= pm0b[nz - 1])
                k = np.clip((pm0b >= pn[None]).sum(axis=0) - 1, 0, nz - 2)
                w = (np.log(pn.astype(f8)) - take(lnp0, k)) / (take(lnp0, k + 1) - take(lnp0, k))
                for nm, src in srcs.items():
                    s0, s1 = take(src, k), take(src, k + 1)
                    val = np.where(b1, src[0], np.where(b2, src[-1], (s0 + (s1 - s0) * w).astype(f4)))
                    dst = dzdt2 if nm == "DZDT" else out_clouds[nm]
                    blk = dst[n, ja - j0:jb - j0, ia:ib_]
                    blk[itag] = val[itag]
    log(f"  hybrid levels: {time.time() - t_c:.1f}s")

    # ---- the environment on the hybrid levels (storm_env)
    grid = vio.ViGrid(nx, ny, nz, g.rot_lon1, g.rot_lat1, g.rot_lon2, g.rot_lat2, hdr_lon, g.cen_lat,
                      hlon.astype(f4), hlat.astype(f4), eta1, eta2)
    fields = dict(pfull=pm1, t=t1, q=q1, u=u1, v=v1, w=dzdt2, z=z1, phalf=p1)
    fields.update({nm.lower(): a_ for nm, a_ in out_clouds.items()})
    env = vio.ViData(grid, rows, fields=fields, i360=i360)
    log(f"--- vi_split completed in {time.time() - t_start:.1f}s ---")
    return env, pert
