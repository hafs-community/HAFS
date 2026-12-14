"""
HAFS VI anl_pert: smooth the storm perturbation, its axisymmetric part and the storm size
correction (hafs_vi anl_pert.f90), with MPI.

authors and history:
     -- 2007, Fortran anl_pert.f90 created by Qingfu Liu (NCEP/EMC); revised by Qingfu Liu, Chanh Kieu,
        JungHoon Shin, Chuan-Kai Wang (2013-2025)
     -- 202611, Python version created by Yonghui Weng (numpy + mpi4py)

Python port of hafs_tools_vi_anl_pert.x (anl_pert.f90, correct_mat.f90 CORT_MAT, grads.f90):

    sym = anl_pert(env, inp, pert, vitline, basin="AL", initopt=0, ismth=1, int_mode=0)

env: split's environment (vi_io.ViData, its lowest level winds), inp: the 0.02-deg VI input (its f10m),
pert: split's vi_io.StormPert, smoothed here in place (storm_pert_new); returns the axisymmetric storm and
the size correction (vi_io.StormSym: storm_sym, storm_size_p, iteration).
anl_pert.f90 is built with 4-byte default reals: the computation is float32 here, as there. RMN_HWRF is
split's mean filter radius (the Fortran reads the first 4 bytes of its 8-byte record as a 4-byte real).
The work is on the storm box and a 120 x 72 cylindrical grid, done by every rank.
"""

import math
import time

import numpy as np
from scipy.spatial import cKDTree

from . import parallel as par
from . import vi_io as vio
from .vi_io import comm

F = np.float32
f8 = np.float64


def log(msg):
    par.log(msg)


def smth_bgrid9(b):
    """SMTH_BGRID9 on a box padded with one ring of zeros: (..., ny+2, nx+2) -> (..., ny, nx), float32."""
    s = (b[..., :-2, :-2] + b[..., :-2, 1:-1] + b[..., :-2, 2:] + b[..., 1:-1, :-2] + b[..., 1:-1, 1:-1]
         + b[..., 1:-1, 2:] + b[..., 2:, :-2] + b[..., 2:, 1:-1] + b[..., 2:, 2:])
    return (s / F(9.0)).astype(F)


def pad1(a):
    return np.pad(a, [(0, 0)] * (a.ndim - 2) + [(1, 1), (1, 1)])


def anl_pert(env, inp, pert, vitline, basin="AL", initopt=0, ismth=0, int_mode=0):
    """Smooth the storm perturbation pert (in place); returns the vi_io.StormSym, see the module doc."""
    t_start = time.time()
    c = comm()
    nproc = c.Get_size()
    ismth_01 = ismth

    pi = F(4.0) * np.arctan(F(1.0))
    pi_deg = F(180.0) / pi
    pi180 = F(1.0) / pi_deg
    dst1 = F(6.371e3) * pi180                     # deg -> km

    # ---- the environment's lowest level wind, the 10-m wind factor
    nx, ny, nz = env.grid.nx, env.grid.ny, env.grid.nz
    kmx = 2 * nz + 1 if nz <= 60 else 121
    u1 = env.rows.gather2d(env["u"][0])
    v1 = env.rows.gather2d(env["v"][0])
    c101 = inp.full("f10m")
    cmax = float(c101.max())
    if cmax < 0.01:
        raise RuntimeError(f"cmax={cmax}")

    # ---- TC vitals (format 5x,I2,26x,I3,A1,I5,A1,9x,I4,1x,I4,1x,I4,I3,I4,4I5,1x,A1)
    L = vitline.rstrip("\n").ljust(95)
    iv = lambda a, b: int(L[a - 1:b]) if L[a - 1:b].strip() else 0
    ipsfc, ipcls, irmax, ivobs, ir_vobs = iv(53, 56), iv(58, 61), iv(63, 66), iv(67, 69), iv(70, 73)
    ir_v4 = [iv(74 + 5 * n, 78 + 5 * n) for n in range(4)]
    depth = L[94]
    vobs = F(ivobs) * F(1.0)
    vobs_o = vobs
    vrmax = F(ir_vobs) * F(1.0)
    if vrmax < F(19.0):
        vrmax = F(19.0)
    vrmax_deg = vrmax / dst1
    psfc_obs = F(ipsfc) * F(100.0)
    psfc_cls = F(ipcls) * F(100.0)
    prmax = F(irmax) * F(1.0)
    r34_obs = np.array([max(0, x) for x in ir_v4], F)
    r34obs, r34obsm, acount = F(0.0), F(0.0), F(0.0)
    for x in r34_obs:
        r34obs = F(r34obs + x)
        acount = F(acount + F(1.0))
        if r34obsm < x:
            r34obsm = x
    if acount > 0:
        r34obs = F(r34obs / acount)

    # ---- split's storm perturbation
    hlat2, hlon2 = env.grid.lat, env.grid.lon
    vlat2, vlon2 = hlat2, hlon2
    st_name, clon_new, clat_new = pert.name, pert.clon_new, pert.clat_new
    iwmin1, iwmax1, jwmin1, jwmax1 = (x + 1 for x in pert.box)
    slpe = pert.slp_env
    box = (jwmax1 - jwmin1 + 1, iwmax1 - iwmin1 + 1)
    slp_1b, t_1b, u_1b, v_1b, q_1b = pert.slp, pert.t, pert.u, pert.v, pert.q
    bj0, bi0 = jwmin1 - 1, iwmin1 - 1              # 0-based box origin
    log(f"vi_pert: {nx}x{ny}x{nz}, KMX {kmx}, storm {st_name}, box i {iwmin1}:{iwmax1} j {jwmin1}:{jwmax1}, "
        f"{nproc} ranks")

    def full2d(b):
        a = np.zeros((ny, nx), F)
        a[bj0:bj0 + box[0], bi0:bi0 + box[1]] = b
        return a

    # ---- storm centre on the H grid, its environment column
    cost = F(math.cos(float(pi180) * clat_new))
    distt = (((hlon2.astype(f8) - clon_new) * float(cost)) ** 2 + (hlat2.astype(f8) - clat_new) ** 2).astype(F)
    rij2 = np.sqrt(distt).astype(F)
    fl = int(np.argmin(distt))            # first minimum (strict >, J outer, I inner)
    jctr, ictr = divmod(fl, nx)

    # ---- box maxima, smoothing
    v_maxk = np.zeros(kmx, F)
    for k in range(kmx):
        v_maxk[k] = F(np.sqrt(float((u_1b[k] * u_1b[k] + v_1b[k] * v_1b[k]).max())))
    if vobs < F(28.0):
        max_iter = 10
    else:
        max_iter = 10 if int_mode == 1 else 5
    if not vobs > F(5.0):
        raise NotImplementedError("vobs <= 5 m/s: not used by the VI")
    n_smth = 0
    while True:
        if initopt == 0 and ismth_01 == 1:
            u_1b = smth_bgrid9(pad1(u_1b))
            v_1b = smth_bgrid9(pad1(v_1b))
            t_1b = smth_bgrid9(pad1(t_1b))
            q_1b = smth_bgrid9(pad1(q_1b))
            slp_1b = smth_bgrid9(pad1(slp_1b))
        vv = u_1b[0] * u_1b[0] + v_1b[0] * v_1b[0]
        fl = int(np.argmax(vv))
        v_maxk[0] = F(np.sqrt(vv.ravel()[fl]))
        j_max1, i_max1 = bj0 + fl // box[1], bi0 + fl % box[1]
        if initopt == 0 and ismth_01 == 1:
            n_smth += 1
            if n_smth >= 2:
                if not (n_smth < max_iter and vrmax_deg < F(1.5) and rij2[j_max1, i_max1] < vrmax_deg):
                    break
        else:
            break
    pert.slp, pert.t, pert.u, pert.v, pert.q = slp_1b, t_1b, u_1b, v_1b, q_1b
    log(f"  smoothing: N_smth {n_smth}, v_max(1) {float(v_maxk[0]):.3f}")

    # ---- maximum 10-m wind, beta
    rmx_d = max(F(2.0), F(F(3.0) * vrmax) / dst1)
    if rmx_d > F(3.5):
        rmx_d = F(3.5)
    u_1f, v_1f = full2d(u_1b[0]), full2d(v_1b[0])

    def first_max(val, mask):
        """first point (J outer, I inner) where val is larger than all before it and mask holds, from 0."""
        w = np.where(mask, val, -np.inf)
        fl_ = int(np.argmax(w))
        if not (w.ravel()[fl_] > 0.0):
            return None
        return divmod(fl_, nx)
    smax2 = (np.sqrt((u_1f + u1) ** 2 + (v_1f + v1) ** 2) * c101).astype(F)
    jm, im = first_max(smax2, rij2 < rmx_d)
    vobs = F(vobs_o / F(c101[jm, im] + F(1.0e-10)))
    beta = F(1.0)
    uu11, vv11 = F(beta * u_1f[jm, im]), F(beta * v_1f[jm, im])
    uum1, vvm1 = u1[jm, im], v1[jm, im]
    qq = F(np.sqrt(F(F(uu11 ** 2 + vv11 ** 2) * vobs ** 2 - F(vv11 * uum1 - uu11 * vvm1) ** 2)))
    beta1 = F(F(-(uum1 * uu11 + vvm1 * vv11) + qq) / F(uu11 ** 2 + vv11 ** 2 + F(1.0e-20)))
    beta1 = min(F(1.5), max(F(0.5), beta1))
    beta = F(beta * beta1)
    u10 = ((beta * u_1f + u1) * c101).astype(F)
    v10 = ((beta * v_1f + v1) * c101).astype(F)
    usct = np.sqrt(u10 ** 2 + v10 ** 2).astype(F)
    j_max, i_max = first_max(usct, rij2 < rmx_d)
    log(f"  beta {float(beta):.4f}, 10-m max wind at i {i_max + 1} j {j_max + 1}")

    # ---- R34 of the model, per quadrant (max distance, first of equal)
    prmax2 = F(F(0.95) * prmax)
    v34kt = F(34.0) / F(1.944)
    rij2 = (rij2 * dst1).astype(F)
    r34_f = np.zeros(4, F)
    jj_, ii_ = np.mgrid[0:ny, 0:nx]
    quads = [(jj_ >= jctr + 1) & (ii_ >= ictr + 1), (jj_ >= jctr + 1) & (ii_ <= ictr - 1),
             (jj_ <= jctr - 1) & (ii_ <= ictr - 1), (jj_ <= jctr - 1) & (ii_ >= ictr + 1)]
    ok = (rij2 < prmax2) & (usct > v34kt)
    for q, m in enumerate(quads):
        sel = ok & m
        if sel.any():
            r34_f[q] = rij2[sel].max()
    del jj_, ii_, quads, ok

    # ---- cylindrical grid: neighbours within 0.05 deg of each point (H and V grids)
    ir1, ir, it1, ir0 = 120, 119, 72, 3
    dr1 = F(0.1)
    da1 = F(F(5.0) * pi180)
    km1 = 3
    radus = (dr1 * np.arange(1, ir1 + 1, dtype=F)).astype(F)
    angl = (da1 * np.arange(it1 + 1, dtype=F)).astype(F)
    glon1 = (clon_new + radus[:, None].astype(f8) * np.cos(angl[None, :it1].astype(f8))).astype(F)    # (ir1, it1)
    glat1 = (clat_new + radus[:, None].astype(f8) * np.sin(angl[None, :it1].astype(f8))).astype(F)
    rct2 = F(F(0.05) * F(0.05))

    def neighbours(lon2, lat2, irange):
        tree = cKDTree(np.column_stack([lon2.ravel().astype(f8), lat2.ravel().astype(f8)]))
        rad = 0.05 / float(cost) * 1.01
        res = {}
        for i in irange:
            for j in range(it1):
                cand = np.array(sorted(tree.query_ball_point([float(glon1[i, j]), float(glat1[i, j])], rad)), np.int64)
                if cand.size:
                    dx = ((glon1[i, j] - lon2.ravel()[cand]) * cost).astype(F)
                    dy = (glat1[i, j] - lat2.ravel()[cand]).astype(F)
                    cand = cand[(dx * dx + dy * dy) < rct2]
                res[i, j] = cand
        return res
    nb_h = neighbours(hlon2, hlat2, range(ir1))
    nb_v = neighbours(vlon2, vlat2, range(ir0 - 1, ir1))
    if max(len(v) for v in nb_h.values()) > 50 or max(len(v) for v in nb_v.values()) > 50:
        raise RuntimeError("more than 50 grid points around a cylindrical grid point (array bound of the Fortran)")

    def cyl_mean(fields_b, nb, irange, nlev):
        """sum of the box fields (nf, nlev, by, bx) at the neighbours, in order, / (count + 1e-20); (nf, nlev, ir1, it1)."""
        out_ = np.zeros((len(fields_b), nlev, ir1, it1), F)
        for (i, j), cand in nb.items():
            if i not in irange:
                continue
            jj, ii = np.divmod(cand, nx)
            jb, ib_ = jj - bj0, ii - bi0
            inb = (jb >= 0) & (jb < box[0]) & (ib_ >= 0) & (ib_ < box[1])
            acc = np.zeros((len(fields_b), nlev), F)
            for n in range(cand.size):
                if inb[n]:
                    acc = (acc + fields_b[:, :nlev, jb[n], ib_[n]]).astype(F)
            out_[:, :, i, j] = (acc / F(F(cand.size) + F(1.0e-20))).astype(F)
        return out_

    # tangential (U_2S) and radial (V_2S) wind of the lowest KM1 levels
    uv2 = cyl_mean(np.stack([u_1b[:km1], v_1b[:km1]]), nb_v, range(ir0 - 1, ir1), km1)
    sa, ca = np.sin(angl[:it1]).astype(F), np.cos(angl[:it1]).astype(F)
    ut = (-sa * uv2[0] + ca * uv2[1]).astype(F)
    vt = (ca * uv2[0] + sa * uv2[1]).astype(F)
    u_2s = np.zeros((kmx, ir1), F)
    v_2s = np.zeros((kmx, ir1), F)
    for k in range(km1):
        for i in range(ir0 - 1, ir1):
            us_ = F(0.0)
            vs_ = F(0.0)
            for j in range(it1):
                us_ = F(us_ + ut[k, i, j])
                vs_ = F(vs_ + vt[k, i, j])
            u_2s[k, i] = F(us_ / F(it1))
            v_2s[k, i] = F(vs_ / F(it1))
    for i in range(ir0 - 1):
        r_wt = F(radus[i] / radus[ir0 - 1])
        u_2s[:km1, i] = (u_2s[:km1, ir0 - 1] * r_wt).astype(F)
        v_2s[:km1, i] = (v_2s[:km1, ir0 - 1] * r_wt).astype(F)
    # T, q and SLP
    tq2 = cyl_mean(np.stack([t_1b, q_1b]), nb_h, range(ir1), kmx)
    t_2s = np.zeros((kmx, ir1), F)
    q_2s = np.zeros((kmx, ir1), F)
    for k in range(kmx):
        for i in range(ir1):
            us_ = F(0.0)
            vs_ = F(0.0)
            for j in range(it1):
                us_ = F(us_ + tq2[0, k, i, j])
                vs_ = F(vs_ + tq2[1, k, i, j])
            t_2s[k, i] = F(us_ / F(it1))
            q_2s[k, i] = F(vs_ / F(it1))
    sl2 = cyl_mean(slp_1b[None, None], nb_h, range(ir1), 1)[0, 0]
    slp_2s = np.zeros((2, ir1), F)
    for i in range(ir1):
        us_ = F(0.0)
        for j in range(it1):
            us_ = F(us_ + sl2[i, j])
        slp_2s[0, i] = F(us_ / F(it1))
    pres_ct = F(F(psfc_obs - psfc_cls) / slp_2s[0, 0])
    slp_2s[1] = (slp_2s[0] * pres_ct).astype(F)
    irad_1 = 1
    for i in range(ir1):
        if abs(slp_2s[1, i]) > F(20.0):
            irad_1 = i + 1
    rad_1 = F(F(F(irad_1) + F(0.5)) * dr1 * dst1)
    fact_p = F(F(F(2.0) * prmax) / F(prmax + rad_1))
    log(f"  axisymmetric storm: fact_p {float(fact_p):.6f}, RAD_1 {float(rad_1):.4f}")

    # ---- storm size correction
    r34mod, r34modm, acount = F(0.0), F(0.0), F(0.0)
    for j in range(4):
        if r34_f[j] <= F(10.0):
            r34_f[j] = F(0.0)
        r34mod = F(r34mod + r34_f[j])
        acount = F(acount + F(1.0))
        if r34modm < r34_f[j]:
            r34modm = r34_f[j]
    if acount > 0:
        r34mod = F(r34mod / acount)
    deg2rad = F(pi / F(180.0))
    deg2m = F(deg2rad * F(6.371e6))
    deg2km = F(deg2rad * F(6.371e3))
    ftmax, ctmin, ctmax = F(1.12), F(0.85), F(1.1)
    dmin = F(min(F(150.0), F(F(0.8) * prmax)) / deg2km)
    roc_add = F(max(F(300.0), F(F(0.8) * prmax)) / deg2km)
    rmax_0 = rij2[j_max, i_max]
    roc1, roc2 = r34modm, r34obsm
    if roc1 < F(50.0) or roc2 < F(50.0):
        roc1 = roc2 = F(50.0)
    rmw1 = max(F(rmax_0 / deg2km), F(0.01))
    rmw2 = F(F(0.5) * F(rmw1 + F(vrmax / deg2km)))
    rmw2_limit = F(F(19.0) / deg2km)
    roc1, roc2 = F(roc1 / deg2km), F(roc2 / deg2km)
    roc1_t, roc2_t = roc1, roc2
    roc_max = max(F(3.3), F(F(F(0.95) * prmax) / deg2km))
    ftmin = F(F(0.95) - F(F(rmax_0 - F(20.0)) * F(0.005)))
    if rmax_0 >= F(40.0):
        ftmin = F(0.85)
    elif rmax_0 <= F(20.0):
        ftmin = F(0.95)

    def ftmin_sm():
        f_ = F(F(1.0) - F(F(rmax_0 - F(20.0)) * F(0.005)))
        if rmax_0 >= F(50.0):
            f_ = F(0.85)
        elif rmax_0 <= F(30.0):
            f_ = F(0.95)
        return f_
    if depth in ("S", "M"):
        ftmin = ftmin_sm()
    v64kt = F(64.0) / F(1.944)
    if vobs_o <= v64kt:
        ftmin = ftmin_sm()
    if rmax_0 < F(19.0) and vrmax < F(19.0):
        ftmin = F(1.0)
    if ftmin < F(0.85):
        ftmin = F(0.85)
    ftmax = F(1.12)
    roc_rat1 = max(F(0.7), min(F(1.3), F(roc1 / roc2)))
    roc1 = F(roc_rat1 * roc2)
    dmax = F(0.0)
    if roc1 < F(rmw1 + dmin) or roc2 < F(rmw2 + dmin):
        dmax = max(F(rmw1 - roc1), F(rmw2 - roc2))
        roc1 = F(F(roc1 + dmax) + dmin)
        roc2 = F(F(roc2 + dmax) + dmin)
        if roc1_t > F(0.5) and roc2_t > F(0.5):
            roc1 = max(roc1, F(F(F(F(0.7) * roc_rat1) + F(F(0.3) * roc1) / roc2) * roc2))
        else:
            roc1 = F(F(roc1 + dmax) + roc_add)
            roc2 = F(F(roc2 + dmax) + roc_add)
    rkx1 = (radus * deg2m).astype(F)
    wkx1 = u_2s[0].copy()
    wkx2 = (u_2s[0] * beta).astype(F)
    if clat_new < 0:
        wkx1 = np.where(wkx1 > 0, F(0.0), wkx1)
        wkx2 = np.where(wkx2 > 0, F(0.0), wkx2)
    else:
        wkx1 = np.where(wkx1 < 0, F(0.0), wkx1)
        wkx2 = np.where(wkx2 < 0, F(0.0), wkx2)
    # 2.*7.292E-5 (REAL(4)) * SIN(REAL(8)): the product in double precision, stored REAL(4)
    ff0 = F(float(F(F(2.0) * F(7.292e-5))) * math.sin(clat_new * float(pi180)))

    def stream(w, rk):
        s_ = np.zeros(ir1, F)
        for n in range(ir - 1, -1, -1):
            force = F(F(F(w[n] / F(rk[n] + F(1.0e-20))) + ff0) * w[n])
            s_[n] = F(s_[n + 1] - F(force * F(rk[n + 1] - rk[n])))
        return s_
    strm1 = stream(wkx1, rkx1)
    if roc1 > roc_max or roc2 > roc_max:
        rocx_rat = F(roc_max / max(roc1, roc2))
        roc1, roc2 = F(rocx_rat * roc1), F(rocx_rat * roc2)
        if roc2 > roc1:
            roc2 = F(F(0.5) * F(roc1 + roc2))
    elif roc1 < F(2.5) or roc2 < F(2.5):
        rocx_rat = F(F(5.0) / F(roc1 + roc2))
        roc1, roc2 = F(rocx_rat * roc1), F(rocx_rat * roc2)
        if roc2 > roc1:
            roc2 = F(F(0.5) * F(roc1 + roc2))
    else:
        if roc2 > roc1:
            roc2 = F(F(0.5) * F(roc1 + roc2))
    rmw2_0, roc2_0 = rmw2, roc2
    rmn_hwrf = F(pert.rmn)
    if rmn_hwrf < F(prmax / deg2km):
        if roc1 > roc2:
            roc2 = roc1
        if rmw1 > rmw2:
            rmw2 = rmw1

    def constrain(rmw2_, roc2_, ftmin_, ftmax_, ctmin_, ctmax_):
        rmw2_ = max(F(ftmin_ * rmw1), min(rmw2_, F(ftmax_ * rmw1)))
        roc2_ = max(F(ctmin_ * roc1), min(roc2_, F(ctmax_ * roc1)))
        return rmw2_, roc2_
    rmw2, roc2 = constrain(rmw2, roc2, ftmin, ftmax, ctmin, ctmax)
    ddd = F(F(1.0) / F(F(roc1 * rmw1) * F(roc1 - rmw1)))
    aaa = F(F(F(rmw2 * F(roc1 ** 2)) - F(F(rmw1 ** 2) * roc2)) * ddd)
    bbb = F(F(F(2.0) * F(F(roc2 * rmw1) - F(roc1 * rmw2))) * ddd)
    if bbb > F(0.1) or bbb < F(-0.1):
        bbb = F(0.1) if bbb > F(0.1) else F(-0.1)
        roc2 = F(F(F(F(F(0.5) * bbb) * roc1) * F(roc1 - rmw1)) + F(F(roc1 * rmw2) / rmw1))
        aaa = F(F(F(rmw2 * F(roc1 ** 2)) - F(F(rmw1 ** 2) * roc2)) * ddd)
    aaa = max(F(0.85), min(aaa, F(1.15)))

    def slp_t_of(aaa_, bbb_):
        radius1 = (aaa_ * radus + F(0.5) * bbb_ * radus ** 2).astype(F)
        rkx2 = (radius1 * deg2m).astype(F)
        strm2 = stream(wkx2, rkx2)
        return F(F(F(slp_2s[0, 0] * strm2[0]) / F(strm1[0] - F(1.0e-20))) + slpe[jctr, ictr])
    slp_t = slp_t_of(aaa, bbb)
    diff_p = F(slp_t - psfc_obs)
    if diff_p < F(-200.0):
        it_flag, n_iter, max_iter2 = 3, 0, 10
        while True:
            n_iter += 1
            rmw2, roc2 = constrain(rmw2, roc2, ftmin, ftmax, ctmin, ctmax)
            ddd = F(F(1.0) / F(F(roc1 * rmw1) * F(roc1 - rmw1)))
            aaa = F(F(F(rmw2 * F(roc1 ** 2)) - F(F(rmw1 ** 2) * roc2)) * ddd)
            bbb = F(F(F(2.0) * F(F(roc2 * rmw1) - F(roc1 * rmw2))) * ddd)
            bbb = max(F(-0.1), min(bbb, F(0.1)))
            aaa = max(F(0.85), min(aaa, F(1.15)))
            if n_iter <= max_iter2:
                slp_t = slp_t_of(aaa, bbb)
                diff_p = F(slp_t - psfc_obs)
                if it_flag in (1, 2):
                    raise NotImplementedError("anl_pert size iteration with it_flag 1/2 (not reached: it_flag=3)")
                break
    log(f"  size correction: aaa {float(aaa):.6f} bbb {float(bbb):.6f} rmw {float(rmw1):.4f} {float(rmw2):.4f} "
        f"roc {float(roc1):.4f} {float(roc2):.4f} SLP_T {float(slp_t):.2f}")

    # ---- CORT_MAT (beta11 = 1: only CFT and IR_1 are used)
    beta11 = F(1.0)
    u_2s1 = (u_2s * beta11).astype(F)
    pi180c = F(F(4.0) * np.arctan(F(1.0)) / F(180.0))          # CORT_MAT: pi180 = pi/180.
    dst1m = F(F(6.371e6) * pi180c)
    rk1 = (radus * dst1m).astype(F)
    rk2 = (radus * dst1m).astype(F)                   # RADIUS1 = RADUS
    w1 = np.where(u_2s[1] < 0, F(0.0), u_2s[1])
    w2 = np.where(u_2s1[1] < 0, F(0.0), u_2s1[1])
    ff0c = F(float(F(F(2.0) * F(7.292e-5))) * math.sin(clat_new * float(pi180c)))
    s1, s2 = np.zeros(ir1, F), np.zeros(ir1, F)
    for n in range(ir1 - 2, -1, -1):
        s1[n] = F(s1[n + 1] - F(F(F(F(w1[n] / F(rk1[n] + F(1.0e-20))) + ff0c) * w1[n]) * F(rk1[n + 1] - rk1[n])))
        s2[n] = F(s2[n + 1] - F(F(F(F(w2[n] / F(rk2[n] + F(1.0e-20))) + ff0c) * w2[n]) * F(rk2[n + 1] - rk2[n])))
    ir_1 = ir1
    for n in range(ir1):
        if abs(s1[n]) > F(0.001):
            ir_1 = n + 1
    ir_2, str_m_rat = None, None
    for n in range(ir_1):
        if max(s2[n], s1[n]) > F(-10.0):
            str_m_rat = F(s2[n] / F(s1[n] - F(1.0e-20)))
            ir_2 = n + 1
            break
    if ir_2 is None:
        raise RuntimeError("CORT_MAT: no radius with stream function > -10")
    cft = np.zeros(ir1, F)
    for n in range(ir_2):
        cft[n] = F(s2[n] / F(s1[n] - F(1.0e-20)))
    for n in range(ir_2 - 1, ir_1):
        cft[n] = min(str_m_rat, F(s2[n] / F(s1[n] - F(1.0e-20))))
    if abs(beta11 - F(1.0)) > F(0.01):
        raise NotImplementedError("CORT_MAT with beta11 != 1 (not reached: beta11 = 1)")
    # INITOPT 0 with T_X = Q_X = SLP_X = 0 and beta11 = 1 leaves the perturbation unchanged
    pw = np.ones(kmx, F)

    sym = vio.StormSym(radius=radus, ir_1=ir_1, clon=clon_new, clat=clat_new, u_2s1=u_2s1, t_2s=t_2s,
                       slp_2s=slp_2s, cft=cft, pw=pw, aaa=aaa, bbb=bbb, fact_p=fact_p, prmax=prmax, rad_1=rad_1,
                       n_smth=n_smth)
    log(f"--- vi_pert completed in {time.time() - t_start:.1f}s ---")
    return sym
