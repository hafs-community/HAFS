"""
HAFS VI anl_bogus: insert the bogus axisymmetric vortex into the environment (hafs_vi anl_bogus.f90), with
MPI.

authors and history:
     -- 2007, Fortran anl_bogus.f90 created by Qingfu Liu (NCEP/EMC); revised by Qingfu Liu, Chanh Kieu,
        JungHoon Shin, Chuan-Kai Wang (2013-2025)
     -- 202611, Python version created by Yonghui Weng (numpy + mpi4py)

Python port of hafs_tools_vi_anl_bogus.x (anl_bogus.f90, convert_axi_xy.f90 axisym_xy_new, correct_mat_2.f90
CORT_MAT_2; relocation/smooth/findlev as anl_combine), used when there is no usable model vortex:

    anl = anl_bogus(env, inp, pert, vitline, fix_dir, basin="AL", vi_cloud=2)

env: split's environment (vi_io.ViData), inp: the VI input (the original pressure, T, q, W, clouds and f10m),
pert: split's vi_io.StormPert (the old storm centre and the mean filter radius), fix_dir: fix_vi with the bogus
vortex hafs_storm_{deep,deep_jtwc,shallow}. Returns the VI analysis (vi_io.ViData, storm_anl_bogus).
RMN is split's mean filter radius (the Fortran reads the first 4 bytes of its 8-byte record as a 4-byte real).
anl_bogus.f90 is built with 4-byte default reals: float32 here. The work is per column or per point (rows of
this rank); the clouds are relocated as in vi_combine (vi_combine.CloudRelocation).
"""

import math
import time

import numpy as np

from . import parallel as par
from .vi_combine import (F, GAMMA, D608, COEF2, COEF3, CloudRelocation, ColWeights, PcstWeights, ex, first_max,
                         lg, pw, read_vital, recompute_p_z, sq8, sqr)
from .vi_enhance import PW_S, AxisymVortex, CortMat2
from . import vi_io as vio
from .vi_io import comm

f8 = np.float64


def log(msg):
    par.log(msg)


def anl_bogus(env, inp, pert, vitline, fix_dir, basin="AL", vi_cloud=0):
    """Insert the bogus vortex into the environment env; returns the VI analysis, see the module doc."""
    MPI = par.MPI
    t_start = time.time()
    c = comm()
    rank, nproc = c.Get_rank(), c.Get_size()
    ivi_cloud = int(vi_cloud)
    pi = F(F(4.0) * F(math.atan(1.0)))
    rad = F(F(1.0) / F(F(180.0) / pi))
    arad = F(F(6.371e6) * rad)
    irange, iwrange = 300, 150

    # ---- split's environment: rows of this rank
    g = env.grid
    nx, ny, nz, i360 = g.nx, g.ny, g.nz, env.i360
    kmx = 121
    rows = env.rows
    j0, j1, nr = rows.j0, rows.j1, rows.nr
    pmid1, t1, q1, u1, v1 = (env[n] for n in ("pfull", "t", "q", "u", "v"))
    z1, p1 = env["z"], env["phalf"]
    hlon, hlat = g.lon, g.lat
    vlon, vlat = hlon, hlat
    eta1, eta2 = g.ak, g.bk
    # ---- the VI input: the original pressure, T, q, W and clouds (W and clouds changed here: copies)
    pm4, t4, q4 = inp["pfull"], inp["t"], inp["q"]
    dzdt = inp["w"].copy()
    cl_names = [n.upper() for n in vio.cloud_names(ivi_cloud)]
    clouds = {nm: inp[nm.lower()].copy() for nm in cl_names}
    c101 = inp.full("f10m")
    log(f"vi_bogus: {nx}x{ny}x{nz}, I360 {i360}, vi_cloud {ivi_cloud}, {nproc} ranks; read {time.time() - t_start:.1f}s")

    # ---- old storm centre (split)
    clon_old, clat_old = pert.clon_new, pert.clat_new
    distt = F((hlon.astype(f8) - clon_old) ** 2 + (hlat.astype(f8) - clat_old) ** 2)
    jcst, icst = (int(x) + 1 for x in np.unravel_index(int(np.argmin(distt)), distt.shape))

    # SLP, surface T and q of the environment
    tv1 = F(t1[0] * F(F(1.0) + F(D608 * q1[0])))
    zmid = F(F(F(z1[0] + z1[1]) * F(0.5)) + F(F(F(F(0.5) * tv1) / GAMMA)
                                             * F(F(F(2.0) - pw(F(p1[0] / pmid1[0]), COEF3))
                                                 - pw(F(p1[1] / pmid1[0]), COEF3))))
    zs1 = z1[0].copy()
    ts1 = F(t1[0] + F(GAMMA * F(zmid - z1[0])))
    qs1 = q1[0].copy()
    a = F(F(GAMMA * zmid) / tv1)
    slp1 = F(pmid1[0] * pw(F(F(1.0) + a), COEF2))
    slp1_full = rows.gather2d(slp1)
    slp1_mean = F(np.cumsum(slp1_full.ravel(), dtype=F)[-1] / F(nx * ny))     # sequential REAL(4) sum
    usc = rows.gather2d(u1[0])
    vsc = rows.gather2d(v1[0])

    # ---- TC vitals; observed max wind reduced to the lowest model level
    vt = read_vital(vitline)
    clat_nhc = float(F(F(vt["iclat"]) * F(0.1)))
    clon_nhc = float(F(F(vt["iclon"]) * F(0.1)))
    sn, ew, depth = vt["sn"], vt["ew"], vt["depth"]
    vobs = vobs_o = F(vt["ivobs"])
    vrmax = max(F(vt["ir_vobs"]), F(19.0))
    psfc_obs = F(F(vt["ipsfc"]) * F(100.0))
    psfc_cls = F(F(vt["ipcls"]) * F(100.0))
    prmax = F(vt["irmax"])
    cost = F(math.cos(clat_nhc * float(rad)))
    dp_obs = F(psfc_cls - psfc_obs)
    vobs = F(vobs + F(0.1))
    z0 = F(F(F(F(0.085) * vobs) - F(0.58)) * F(1.0e-3))
    jm, im = ny // 2 - 1, nx // 2 - 1                         # Z1(NX/2, NY/2, 1:2)
    own = rows.owner(jm)
    zc = np.empty(2, F)
    if rank == own:
        zc[:] = z1[:2, jm - j0, im]
    c.Bcast(zc, root=own)
    delt_z1 = F(F(0.5) * F(zc[1] - zc[0]))
    if F(F(1.944) * vobs) > F(60.0):
        vobs = F(F(F(F(F(3.7037) + vobs) / F(1.12)) * lg(F(delt_z1 / z0))) / lg(F(F(10.0) / z0)))
    else:
        vobs = F(F(vobs * lg(F(delt_z1 / z0))) / lg(F(F(10.0) / z0)))
    if sn == "S":
        clat_nhc = -clat_nhc
    if ew == "W":
        clon_nhc = -clon_nhc
    if i360 == 360 and clon_nhc < 0:
        clon_nhc += 360.0
    pwk = PW_S.copy() if (depth == "S" or vt["id"] >= 90) else np.ones(kmx, F)

    # ---- new storm centre, the environment wind there, SLP of the environment
    distt = F(((hlon.astype(f8) - clon_nhc) * f8(cost)) ** 2 + (hlat.astype(f8) - clat_nhc) ** 2)
    jctr, ictr = (int(x) + 1 for x in np.unravel_index(int(np.argmin(distt)), distt.shape))
    del distt
    vc = F(np.sqrt(F(sqr(usc[jctr - 1, ictr - 1]) + sqr(vsc[jctr - 1, ictr - 1]))))
    vt_c = F(0.0)
    for _ in range(21 * 21):
        vt_c = F(vt_c + vc)
    vt_c = F(vt_c / F(441.0))
    vd_c = F(vobs - vt_c)
    pt_c = F(0.0)
    for jj in range(jctr - 2, jctr + 3):
        for ii in range(ictr - 2, ictr + 3):
            pt_c = F(pt_c + F(slp1_full[jj - 1, ii - 1] * F(1.0)))
    psfc_env = F(pt_c / F(F(25.0) + F(1.0e-20)))
    psfc_obs1 = min(F(-0.01), F(psfc_obs - psfc_env))
    rmn = F(pert.rmn)
    log(f"  centres: old (i,j) ({icst},{jcst}), new ({ictr},{jctr}); vobs(level 1) {float(vobs):.4f}, vt_c "
        f"{float(vt_c):.4f}, vd_c {float(vd_c):.4f}, psfc_env {float(psfc_env):.1f}, RMN {float(rmn):.5f}")

    # ---- the bogus vortex
    if depth == "S":
        nhct = 77
    elif depth == "M":
        nhct = 76
    elif depth == "D" and vd_c > F(27.0):
        nhct = 75
    else:
        nhct = 77
    fname = {75: "hafs_storm_deep" if basin in ("AL", "EP", "CP") else "hafs_storm_deep_jtwc",
             76: "hafs_storm_shallow", 77: "hafs_storm_shallow"}[nhct]
    log(f"  bogus vortex file {fname} (fort.{nhct})")
    vx = AxisymVortex(f"{fix_dir}/{fname}", clon_nhc, clat_nhc, vd_c, dp_obs, vrmax, prmax, sn, 0.5, rmn=rmn)
    rmn = vx.rmn
    radius2 = F(vx.rp1 / arad)
    usc1, vsc1 = vx.uv(vlon, vlat, k=0)
    usc1, vsc1 = usc1[0], vsc1[0]
    uscm, vscm = usc, vsc

    # ---- beta: the 10-m wind of the vortex plus the environment reaches the observed one
    d_max = F(4.5) if (vobs > F(30.0) and clat_nhc > 30.0) else F(3.5)
    d_max = min(d_max, F(F(0.8) * rmn))
    dist = sq8(((vlon.astype(f8) - clon_nhc) * f8(cost)) ** 2 + (vlat.astype(f8) - clat_nhc) ** 2)
    vm2 = F(F(np.sqrt(F(F(usc1 * usc1) + F(vsc1 * vsc1)))) * c101)
    pos = first_max(vm2, dist < d_max)
    vmax_s = vm2[pos] if pos is not None else F(0.0)
    vm2 = F(F(np.sqrt(F(sqr(F(usc1 + uscm)) + sqr(F(vsc1 + vscm))))) * c101)
    pos = first_max(vm2, dist < d_max)
    if pos is None:
        raise RuntimeError("no surface wind within d_max of the storm centre")
    vobs = F(vobs_o / F(c101[pos] + F(1.0e-10)))
    rmx_d = F(F(1.2) * math.sqrt((float(vlon[pos]) - clon_nhc) ** 2 + (float(vlat[pos]) - clat_nhc) ** 2))
    rmx_d = max(min(rmx_d, F(3.5)), F(2.0))
    r_dist = sq8((vlon.astype(f8) - clon_nhc) ** 2 + (vlat.astype(f8) - clat_nhc) ** 2)
    pos = first_max(vm2, r_dist < rmx_d)
    vobs = F(vobs_o / F(c101[pos] + F(1.0e-10)))
    uu11, vv11, uum1, vvm1 = usc1[pos], vsc1[pos], uscm[pos], vscm[pos]
    with np.errstate(invalid="ignore"):
        qq = F(np.sqrt(F(F(F(F(uu11 * uu11) + F(vv11 * vv11)) * F(vobs * vobs))
                         - sqr(F(F(vv11 * uum1) - F(uu11 * vvm1))))))
    beta = F(F(F(-F(F(uum1 * uu11) + F(vvm1 * vv11))) + qq) / F(F(F(uu11 * uu11) + F(vv11 * vv11)) + F(1.0e-20)))
    v_min = min(F(10.0), max(F(8.0), F(F(0.6) * vobs)))
    if abs(clat_nhc) < 15.0:
        v_min = F(10.0)
    bmin = F(v_min / vmax_s)
    beta = bmin if np.isnan(beta) else max(beta, bmin)
    ps_c1 = min(F(-dp_obs), psfc_obs1)
    log(f"  vmax_s {float(vmax_s):.4f}, RMX_d {float(rmx_d):.4f}, beta {float(beta):.5f}, PS_C1 {float(ps_c1):.2f}")

    # ---- SLP and T of the vortex (CORT_MAT_2), q of the vortex kept at constant RH
    cm = CortMat2(vx, radius2, clon_nhc, clat_nhc, ps_c1, beta, sn, bogus=True)
    slp_1 = cm.apply(cm.weights(hlon[j0:j1], hlat[j0:j1]), cm.rpb)
    tx = cm.apply(cm.weights(hlon[j0:j1], hlat[j0:j1]), cm.ctmp)
    t_v, q_v = vx.hfields(hlon[j0:j1], hlat[j0:j1])
    tenv = vx.temp_e[:, None, None]
    t_1 = F(tx * pwk[:, None, None])
    q_1 = F(ex(F(F(F(4302.645) * F(F(tenv + t_1) - F(tenv + t_v)))
                 / F(F(F(tenv + t_1) - F(29.66)) * F(F(tenv + t_v) - F(29.66))))) * q_v)
    del tx, t_v, q_v
    slp1 = F(slp1 + slp_1)
    ts1 = F(ts1 + t_1[0])
    esrr = ex(F(F(F(4302.645) * F(ts1 - t4[0])) / F(F(ts1 - F(29.66)) * F(t4[0] - F(29.66)))))
    qs1 = F(q4[0] + F(F(esrr - F(1.0)) * q4[0]))
    pmid1, p1, pd1, _ = recompute_p_z(slp1, zs1, ts1, qs1, t1[:1], q1[:1], eta1, eta2)
    pcst = vx.pcst
    pcst1 = F(F(pcst * slp1_mean) / pcst[0])
    pwt = PcstWeights(pmid1.reshape(nz, -1), pcst1)
    t1 = pwt.add(t1.reshape(nz, -1), t_1.reshape(kmx, -1).astype(f8)).reshape(t1.shape)
    q1 = pwt.add(q1.reshape(nz, -1), q_1.reshape(kmx, -1).astype(f8)).reshape(q1.shape)
    del t_1, q_1, pwt
    esrr = ex(F(F(F(4302.645) * F(t1 - t4)) / F(F(t1 - F(29.66)) * F(t4 - F(29.66)))))
    q1_gfs = F(q4 + F(F(esrr - F(1.0)) * q4))
    q1 = F(F(F(0.2) * q1) + F(F(0.8) * q1_gfs))
    del esrr, q1_gfs
    ts1 = F(t1[0] + F(F(GAMMA * F(z1[1] - z1[0])) * F(0.5)))
    qs1 = q1[0].copy()

    # ---- clouds and W of the original data, relocated to the new centre
    cr = None
    if ivi_cloud >= 1:
        t0 = time.time()
        cr = CloudRelocation(rows, nx, ny, ictr, jctr, icst, jcst, irange, iwrange, pcst)
        cr.to_pcst({"QC": clouds["QC"], "QR": clouds["QR"], "QS": clouds["QS"], "QG": clouds["QG"],
                    "QI": clouds["QI"], "DZDT": dzdt, **{nm: clouds[nm] for nm in ("NCI", "NCR") if nm in clouds}},
                   pm4)
        cr.relocate(0)
        log(f"  clouds on PCST and relocation ({cr.nslabs} level slabs): {time.time() - t0:.1f}s")
    del pm4, t4, q4
    pmid1, p1, pd1, z1 = recompute_p_z(slp1, zs1, ts1, qs1, t1, q1, eta1, eta2)

    # ---- U, V: the vortex wind (x beta x PW) on the pressure levels of each column
    u_1, v_1 = vx.uv(vlon[j0:j1], vlat[j0:j1])
    u_1 = F(F(u_1 * beta) * pwk[:, None, None])
    v_1 = F(F(v_1 * beta) * pwk[:, None, None])
    pcst2 = F(F(pmid1[0][None] * pcst[:, None, None]) / pcst[0])
    cw = ColWeights(pmid1.reshape(nz, -1), pcst2.reshape(kmx, -1))
    u1 = cw.add(u1.reshape(nz, -1), u_1.reshape(kmx, -1).astype(f8)).reshape(u1.shape)
    v1 = cw.add(v1.reshape(nz, -1), v_1.reshape(kmx, -1).astype(f8)).reshape(v1.shape)
    del u_1, v_1, pcst2, cw
    if cr is not None:
        cr.put(pmid1, {"DZDT": dzdt, **clouds})
    press1 = F(c.allreduce(float(slp1.min()) if nr else 1.0e20, op=MPI.MIN))
    log(f"  min SLP {float(press1):.1f} (obs {float(psfc_obs):.1f})")

    # ---- storm_anl_bogus
    fields = dict(pfull=pmid1, t=t1, q=q1, u=u1, v=v1, w=dzdt, z=z1, phalf=p1)
    fields.update({nm.lower(): clouds[nm] for nm in cl_names})
    log(f"--- vi_bogus completed in {time.time() - t_start:.1f}s ---")
    return vio.ViData(g, rows, fields=fields, i360=i360)
