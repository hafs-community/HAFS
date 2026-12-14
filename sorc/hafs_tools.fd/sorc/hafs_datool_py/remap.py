"""Source grid -> target grid weights and merges (search_nearst_grid, cal_grid_weight and
combine_grids_for_remap in sub_tools.f90).

authors and history:
     -- 202102, Fortran sub_tools.f90 created by Yonghui Weng
     -- 202611, Python version created by Yonghui Weng

nearest_in_bins finds the nearest source point of each target point among the source points of
its search bin, as search_nearst_grid; stencil_weights and weight_box are cal_grid_weight's
stencil weights. grid_weights (hafsvi_preproc, hafsvi_postproc: relax zone at the source domain
edge) and vortex_weights (vortexreplace: vortex radius) differ only in the target weight.
"""

import numpy as np
from scipy.spatial import cKDTree

from .constants import R_EARTH, R_SCALE, VMIN, VMAX
from .grids import center, nint

# 5-point stencil (dj, di) in the order of the cal_grid_weight loops: S, W, C, E, N
STENCIL = np.array([(-1, 0), (0, -1), (0, 0), (0, 1), (1, 0)])


def earth_dist(lon1, lat1, lon2, lat2):
    """Great-circle distance (m), haversine form, R as in earth_dist."""
    p1, p2 = np.radians(lat1), np.radians(lat2)
    a = np.sin(0.5 * (p2 - p1)) ** 2 + np.cos(p1) * np.cos(p2) * np.sin(0.5 * np.radians(lon2 - lon1)) ** 2
    return 2.0 * R_EARTH * np.arcsin(np.sqrt(np.minimum(a, 1.0)))


def _xyz(lon, lat):
    lo, la = np.radians(np.asarray(lon, np.float64)), np.radians(np.asarray(lat, np.float64))
    c = np.cos(la)
    return np.column_stack([(c * np.cos(lo)).ravel(), (c * np.sin(lo)).ravel(), np.sin(la).ravel()])


def _spacing(lon, lat):
    """Grid spacing (deg) at the domain centre, truncated to 0.01 (search_nearst_grid)."""
    ny, nx = lon.shape
    i, j = nx // 2 - 1, ny // 2 - 1
    d = np.hypot(float(lon[j, i]) - float(lon[j + 1, i + 1]), float(lat[j, i]) - float(lat[j + 1, i + 1]))
    return int(d * 100.0) / 100.0


def grid_weights(slon, slat, dlon, dlat, relax, max_points, core=None):
    """search_nearst_grid + cal_grid_weight for VI (src) -> restart (dst).

    Returns a dict over the bounding box of the dst points that get VI data:
      j0, j1, i0, i1 : box (python slice bounds) in the dst grid
      src  (npt, by, bx) int32  : flat VI index of each stencil point, -1 = none
      w    (npt, by, bx) float32: VI weights, already scaled by (1 - dw)
      dw   (by, bx)      float32: restart weight (1 where no VI point)
      c    (by, bx)      float32: core weight of the hybrid merge (only with core =
                                 (centre lon, centre lat, r1, r2), r1, r2 in km)
    or None when the VI domain does not touch the dst grid.
    """
    sny, snx = slon.shape
    dny, dnx = dlon.shape
    # put the VI longitudes in the same 360-period as the restart grid
    # (search_nearst_grid, hafs_datool_20261022)
    slon = slon + 360.0 * nint((center(dlon) - center(slon)) / 360.0)

    # nearest VI point in the search bin of each dst point (search_nearst_grid)
    r = nearest_in_bins(slon, slat, dlon, dlat)
    if r is None:
        return None
    jd, idd, near = r
    js, iss = np.divmod(near, snx)

    jj, ii, w = stencil_weights(slon, slat, dlon, dlat, jd, idd, js, iss, max_points)

    # relax zone near the VI domain edge (1-based indices as in Fortran)
    ixs, jxs = iss + 1, js + 1
    min_src = np.minimum.reduce([ixs, jxs, snx - ixs, sny - jxs])
    min_dst = np.minimum.reduce([idd + 1, jd + 1, dnx - idd - 1, dny - jd - 1])
    if relax > 0:
        dw = np.where((min_src <= relax) & (min_dst > 2), (relax - min_src) / relax, 0.0)
    else:
        dw = np.zeros(jd.size)
    w *= 1.0 - dw

    out = weight_box(jd, idd, jj, ii, snx, w, dw)
    j0, j1, i0, i1 = out["j0"], out["j1"], out["i0"], out["i1"]
    if core is not None:
        clon, clat, r1, r2 = core
        out["c"] = core_weight(dlon[j0:j1, i0:i1], dlat[j0:j1, i0:i1], clon, clat, r1, r2)
    return out


def nearest_in_bins(slon, slat, dlon, dlat):
    """search_nearst_grid (hafs_datool_20261022): for every dst point, the nearest src point
    among the src points listed in the dst point's search bin, where each src point is listed in
    its own bin and the 8 bins around it. Returns (jd, id, src flat index) of the dst points that
    get one, or None."""
    snx = slon.shape[1]
    # src longitudes in the same 360-period as the dst grid
    slon = slon + 360.0 * nint((center(dlon) - center(slon)) / 360.0)
    d_ll = max(0.1, _spacing(slon, slat), _spacing(dlon, dlat))
    lon0 = np.trunc((min(slon.min(), dlon.min()) - 5 * d_ll) * 10) / 10
    lat0 = np.trunc((min(slat.min(), dlat.min()) - 5 * d_ll) * 10) / 10
    sbi = ((slon - lon0) / d_ll).astype(np.int64).ravel()
    sbj = ((slat - lat0) / d_ll).astype(np.int64).ravel()
    dbi = ((dlon - lon0) / d_ll).astype(np.int64)
    dbj = ((dlat - lat0) / d_ll).astype(np.int64)
    nbx, nby = int(max(sbi.max(), dbi.max())) + 2, int(max(sbj.max(), dbj.max())) + 2
    cnt = np.zeros(nby * nbx, np.int64)
    for dj in (-1, 0, 1):
        for di in (-1, 0, 1):
            bj, bi = sbj + dj, sbi + di
            ok = (bj >= 0) & (bj < nby) & (bi >= 0) & (bi < nbx)
            cnt += np.bincount(bj[ok] * nbx + bi[ok], minlength=nby * nbx)
    found = cnt.reshape(nby, nbx)[dbj, dbi] > 0
    jd, idd = np.nonzero(found)
    if jd.size == 0:
        return None
    pbi, pbj = dbi[jd, idd], dbj[jd, idd]

    # candidates of a bin are less than 2 bins apart in lon and lat: < 3 d_ll deg
    tree = cKDTree(_xyz(slon, slat))
    xyz = _xyz(dlon[jd, idd], dlat[jd, idd])
    rmax = 2.0 * np.sin(np.radians(3.0 * d_ll) / 2.0)
    k = min(8, sbi.size)
    dist, nn = tree.query(xyz, k=k, distance_upper_bound=rmax)
    if k == 1:
        dist, nn = dist[:, None], nn[:, None]
    has = nn < sbi.size
    nns = np.where(has, nn, 0)
    ok = has & (np.abs(sbi[nns] - pbi[:, None]) <= 1) & (np.abs(sbj[nns] - pbj[:, None]) <= 1)
    near = np.where(ok.any(1), nns[np.arange(nn.shape[0]), ok.argmax(1)], -1)
    # the nearest candidate is not among the k nearest src points (dst points just outside the
    # src domain): search all src points within rmax
    for p in np.flatnonzero((near < 0) & has.all(1)):
        c = np.array(tree.query_ball_point(xyz[p], rmax), np.int64)
        c = c[(np.abs(sbi[c] - pbi[p]) <= 1) & (np.abs(sbj[c] - pbj[p]) <= 1)] if c.size else c
        if c.size:
            near[p] = c[np.argmin(((tree.data[c] - xyz[p]) ** 2).sum(1))]
    keep = near >= 0
    return jd[keep], idd[keep], near[keep]


def stencil_weights(slon, slat, dlon, dlat, jd, idd, js, iss, max_points):
    """cal_grid_weight: for the dst points (jd, idd) with nearest src point (js, iss), the first
    max_points (at most 5) points of the 5-point stencil in the Fortran order (S, W, C, E, N),
    edge points folded inwards, and their weights exp(-r/2 km), normalized.
    Returns jj, ii (npt, n) src indices and w (npt, n)."""
    sny, snx = slon.shape
    offs = STENCIL[:max(1, min(5, max_points))]
    jj = js[None, :] + offs[:, 0, None]
    ii = iss[None, :] + offs[:, 1, None]
    jj = np.where(jj < 0, 2, np.where(jj > sny - 1, sny - 3, jj))
    ii = np.where(ii < 0, 2, np.where(ii > snx - 1, snx - 3, ii))
    w = np.exp(-earth_dist(slon[jj, ii], slat[jj, ii], dlon[jd, idd][None], dlat[jd, idd][None]) / R_SCALE)
    if len(offs) == 1:
        w[:] = 1.0
    else:
        s = w.sum(0)
        w = np.where(s > 0, w / np.where(s > 0, s, 1.0), 1.0 / len(offs))
    return jj, ii, w


def weight_box(jd, idd, jj, ii, snx, w, dw):
    """The weights of the dst points (jd, idd) on their bounding box: dict j0, j1, i0, i1 (box
    slice bounds), src (npt, by, bx) int32 flat src index (-1 = none), w (npt, by, bx) float32
    src weights, dw (by, bx) float32 dst weight (1 where no src point)."""
    j0, j1, i0, i1 = int(jd.min()), int(jd.max()) + 1, int(idd.min()), int(idd.max()) + 1
    by, bx = j1 - j0, i1 - i0
    src = np.full((jj.shape[0], by, bx), -1, np.int32)
    wb = np.zeros((jj.shape[0], by, bx), np.float32)
    dwb = np.ones((by, bx), np.float32)
    src[:, jd - j0, idd - i0] = jj * snx + ii
    wb[:, jd - j0, idd - i0] = w
    dwb[jd - j0, idd - i0] = dw
    return dict(j0=j0, j1=j1, i0=i0, i1=i1, src=src, w=wb, dw=dwb)


def check_core_radius(r):
    """--core_radius R1 R2 in km: 0 <= R1 < R2, R2 >= 20 (R2 < 20 is taken for degrees, the former
    hafsvi_postproc unit)."""
    if r[0] < 0 or r[1] <= r[0]:
        raise ValueError(f"--core_radius {r[0]:g} {r[1]:g}: expected 0 <= R1 < R2 (km)")
    if r[1] < 20.0:
        raise ValueError(f"--core_radius {r[0]:g} {r[1]:g}: the core radius is in km (degrees before "
                         f"2026-11-03); e.g. 3 5 deg is --core_radius 333.7 556.2")


def core_weight(lon, lat, clon, clat, r1, r2):
    """Core weight of the hybrid merge on the points (lon, lat): 1 within r1 km of the storm
    centre (clon, clat), 0 beyond r2 km, linear in between; float32."""
    d = earth_dist(lon, lat, clon, clat) / 1000.0
    return np.clip((r2 - d) / max(r2 - r1, 1e-6), 0.0, 1.0).astype(np.float32)


def vortex_weights(sgrid, dgrid, g, tc_lon, tc_lat, r1, r2, max_points, core=None):
    """search_nearst_grid + cal_grid_weight with tc%vortexrep=1 for src -> dst on grid g.

    Returns a dict over the bounding box of the dst points that get src data (dw < 1):
      j0, j1, i0, i1 : box (python slice bounds) in the dst grid
      src  (npt, by, bx) int32  : flat src index of each stencil point, -1 = none
      w    (npt, by, bx) float32: src weights, already scaled by (1 - dw)
      dw   (by, bx)      float32: dst weight (1 where no src data)
      c    (by, bx)      float32: core weight of the hybrid merge, 1 within R1 km of the storm
                                 centre, 0 beyond R2 (only with core = (R1, R2))
      nfound, ncore, nmerge     : dst points with a src point, with dw = 0, with dw < 1
    or None when no dst point gets src data.
    """
    slon, slat = sgrid.lonlat(g)
    dlon, dlat = dgrid.lonlat(g)
    sny, snx = slon.shape
    r = nearest_in_bins(slon, slat, dlon, dlat)
    if r is None:
        return None
    jd, idd, near = r
    nfound = jd.size
    js, iss = np.divmod(near, snx)
    # vortex weight from the distance of the nearest src point to the storm centre
    dis = earth_dist(slon[js, iss], slat[js, iss], tc_lon, tc_lat) / 1000.0
    dw = np.clip((dis - r1) / (r2 - r1), 0.0, 1.0)
    m = dw < 1.0
    if not m.any():
        return None
    jd, idd, js, iss, dw = jd[m], idd[m], js[m], iss[m], dw[m]

    jj, ii, w = stencil_weights(slon, slat, dlon, dlat, jd, idd, js, iss, max_points)
    w *= 1.0 - dw

    out = weight_box(jd, idd, jj, ii, snx, w, dw)
    out.update(nfound=nfound, ncore=int((dw == 0).sum()), nmerge=int(dw.size))
    j0, j1, i0, i1 = out["j0"], out["j1"], out["i0"], out["i1"]
    if core is not None:
        c1, c2 = core
        out["c"] = core_weight(dlon[j0:j1, i0:i1], dlat[j0:j1, i0:i1], tc_lon, tc_lat, c1, c2)
    return out


def relax_weights(sgrid, dgrid, g, relax, max_points):
    """search_nearst_grid + cal_grid_weight with tc%vortexrep=0 (hafs_datool.x remap) for
    src -> dst on grid g: inside the source domain the target weight is 0, except within relax
    points of the source domain edge (target points more than 2 points from the target edge),
    where it grows linearly to 1 at the edge. relax < 0: the Fortran default,
    min(30, min(source and target T-grid sizes) / 10). Same dict as vortex_weights, or None."""
    if relax < 0:
        relax = min(30, min(sgrid.nx, sgrid.ny, dgrid.nx, dgrid.ny) // 10)
    slon, slat = sgrid.lonlat(g)
    dlon, dlat = dgrid.lonlat(g)
    out = grid_weights(slon, slat, dlon, dlat, relax, max_points)
    if out is None or not (out["dw"] < 1.0).any():
        return None
    # the box of the points that get source data (dw < 1): the source's edge points have dw = 1
    bj, bi = np.nonzero(out["dw"] < 1.0)
    j0, j1, i0, i1 = int(bj.min()), int(bj.max()) + 1, int(bi.min()), int(bi.max()) + 1
    for k in ("src", "w"):
        out[k] = np.ascontiguousarray(out[k][:, j0:j1, i0:i1])
    out["dw"] = np.ascontiguousarray(out["dw"][j0:j1, i0:i1])
    out.update(j0=out["j0"] + j0, j1=out["j0"] + j1, i0=out["i0"] + i0, i1=out["i0"] + i1)
    out.update(relax=relax, ncore=int((out["dw"] == 0).sum()), nmerge=int((out["dw"] < 1.0).sum()))
    return out


def merge(vi, dst, wt, oj=0, oi=0):
    """combine_grids_for_remap inside the weight box, in place.

    vi: source 2-D field; dst: target 2-D array whose [0, 0] is grid point (oj, oi).
    Points without any valid contribution keep their dst value (the Fortran writes MISSING,
    9.999e20, which a restart must not get). Returns their number.
    """
    if wt is None:
        return 0
    box = dst[wt["j0"] - oj:wt["j1"] - oj, wt["i0"] - oi:wt["i1"] - oi]
    d = box.astype(np.float64)
    vflat = vi.ravel()
    out = np.zeros(d.shape)
    cnt = np.zeros(d.shape, np.int16)
    for n in range(wt["src"].shape[0]):
        idx, w = wt["src"][n], wt["w"][n]
        val = vflat[np.maximum(idx, 0)].astype(np.float64)
        ok = (idx >= 0) & (w > 0) & (w <= 1) & (val >= VMIN) & (val <= VMAX)
        out += np.where(ok, w * val, 0.0)
        cnt += ok
    dw = wt["dw"]
    ok = (dw > 0) & (dw <= 1) & (d >= VMIN) & (d <= VMAX)
    out += np.where(ok, dw * d, 0.0)
    cnt += ok
    none = cnt == 0
    out[none] = d[none]
    box[...] = out
    return int(none.sum())


def merge_increment(anl, inp, dst, d0, wt, oj=0, oi=0, core=True):
    """Add one storm's change (analysis - its input / background) inside the weight box, in place:
    dst += sum_n w_n * (anl_n - ref_n),  ref_n = c * d0 + (1 - c) * inp_n.

    anl, inp: the storm's VI analysis and VI input (2-D, VI grid); d0: the restart
    before any storm (same shape and origin as dst); c = wt["c"] (hybrid merge) or
    0 (increment merge, or core=False). c = 1 gives the replace merge,
    sum(w * anl) + dw * d0; c = 0 adds the increment, which the weights fade to 0
    over the relax zone. Restart points without VI data are unchanged.
    """
    if wt is None:
        return
    sl = (slice(wt["j0"] - oj, wt["j1"] - oj), slice(wt["i0"] - oi, wt["i1"] - oi))
    box, b0 = dst[sl], d0[sl].astype(np.float64)
    c = wt["c"].astype(np.float64) if ("c" in wt and core) else 0.0
    aflat, iflat = anl.ravel(), inp.ravel()
    valid = lambda x: (x >= VMIN) & (x <= VMAX)
    add = np.zeros(box.shape)
    for n in range(wt["src"].shape[0]):
        idx, w = wt["src"][n], wt["w"][n]
        a = aflat[np.maximum(idx, 0)].astype(np.float64)
        b = iflat[np.maximum(idx, 0)].astype(np.float64)
        ok = (idx >= 0) & (w > 0) & (w <= 1) & valid(a) & valid(b) & valid(b0)
        add += np.where(ok, w * (a - (c * b0 + (1.0 - c) * b)), 0.0)
    box[...] = np.where(valid(box), box + add, box)


def union_box(wts):
    wts = [w for w in wts if w is not None]
    if not wts:
        return None
    return (min(w["j0"] for w in wts), max(w["j1"] for w in wts),
            min(w["i0"] for w in wts), max(w["i1"] for w in wts))


def affected(wt, shape):
    """Points of the full grid that get src data from weights wt."""
    a = np.zeros(shape, bool)
    if wt is not None:
        a[wt["j0"]:wt["j1"], wt["i0"]:wt["i1"]] = wt["dw"] < 1.0
    return a


def row_band(mask):
    rows = np.flatnonzero(mask.any(1))
    return (int(rows[0]), int(rows[-1]) + 1) if rows.size else None
