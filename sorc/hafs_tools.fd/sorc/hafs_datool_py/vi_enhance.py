"""
HAFS VI anl_enhance: enhance a too-weak vortex with the bogus axisymmetric vortex (hafs_vi anl_enhance.f90),
with MPI.

authors and history:
     -- 2007, Fortran anl_enhance.f90 created by Qingfu Liu (NCEP/EMC); revised by Qingfu Liu, Chanh Kieu,
        JungHoon Shin, Chuan-Kai Wang (2013-2025)
     -- 202611, Python version created by Yonghui Weng (numpy + mpi4py)

Python port of hafs_tools_vi_anl_enhance.x (anl_enhance.f90, convert_axi_xy.f90 axisym_xy_new,
correct_mat_2.f90 CORT_MAT_2), run when anl_combine found the combined vortex too weak:

    anl, txt = anl_enhance(env_new, inp, vitline, flag, param, fix_dir, basin="AL", iflag_cold=1, vi_cloud=2,
                           ithres=1)

env_new: anl_combine's environment with the vortex (vi_io.ViData, changed in place), inp: the VI input the
perturbation came from (f10m), flag and param: anl_combine's flag_file (TWMAX, RWMAX1, fact, psfc_obs) and
parameter (RMW2, ROC2_save) values, fix_dir: fix_vi with the bogus vortex hafs_storm_{deep,deep_jtwc,shallow}.
Returns the VI analysis (vi_io.ViData, storm_anl_enhance) and its storm_txt values.
anl_enhance.f90 is built with 4-byte default reals: float32 here (REAL(8) storm centre and WRK as there).
The work is per column or per point: every rank does its rows; the 2-D searches use gathered level-1 fields.
"""

import math
import time

import numpy as np

from . import parallel as par
from .vi_combine import (F, GAMMA, D608, COEF2, COEF3, PI180, ColWeights, PcstWeights, ex, first_max, lg,
                         pw, read_vital, recompute_p_z, sq8, sqr)
from . import vi_io as vio
from .vi_io import RecFile, comm

f8 = np.float64
PW_TAPER = [0.95, 0.9, 0.85, 0.8, 0.75, 0.7, 0.65, 0.6, 0.55, 0.5, 0.45, 0.4, 0.35, 0.3, 0.25, 0.2, 0.15, 0.1, 0.05]
PW_S = np.array([1.0] * 42 + PW_TAPER + [0.0] * 60, F)          # shallow storm: vortex up to level 61
PW_M = np.array([1.0] * 50 + PW_TAPER + [0.0] * 52, F)          # medium storm: up to level 69


def log(msg):
    par.log(msg)


# ---------------------------------------------------------------- convert_axi_xy.f90
class AxisymVortex:
    """axisym_xy_new: the bogus axisymmetric vortex (fix file), smoothed, stretched to the observed RMW
    and ROCI and cut off; the vortex at the storm centre: wind uv() (V points), T and q hfields() (H points).
    ur_scale reduces the radial wind (convergence). rmn (anl_bogus: the split filter radius, deg) sets the
    cut-off radius as anl_bogus (between the filter radius and the RMW, at least 1.1 ROCI); without it, as
    anl_enhance (0.9 ROCI)."""

    IR, KMAX = 200, 121

    def __init__(self, path, clon, clat, vobs, dp_obs, vrmax, prmax, sn, ur_scale, rmn=None):
        ir, kmax = self.IR, self.KMAX
        ir1 = ir + 1
        pi = F(F(4.0) * F(math.atan(1.0)))
        pi180 = F(pi / F(180.0))
        self.arad = arad = F(F(6.371e6) * pi180)
        deg2m = arad
        self.cost = F(math.cos(clat * float(pi180)))
        self.clon, self.clat = clon, clat
        fv = RecFile(path)
        self.pcst = fv.raw(2, ">f4")[:kmax].astype(F)
        self.temp_e = fv.raw(3, ">f4")[:kmax].astype(F)
        rp = F(arad * fv.raw(4, ">f4")[:ir1].astype(F))
        ur = np.empty((kmax, ir1), F)
        th = np.empty((kmax, ir1), F)
        for k in range(kmax):
            ur[k] = fv.raw(5 + 2 * k, ">f4")[:ir1]
            th[k] = fv.raw(6 + 2 * k, ">f4")[:ir1]
        ur = F(ur * F(ur_scale))                                   # reduce the convergence
        r = 5 + 2 * kmax
        ps = fv.raw(r, ">f4")[:ir].astype(F)
        t = np.empty((kmax, ir), F)
        q = np.empty((kmax, ir), F)
        for k in range(kmax):
            t[k] = fv.raw(r + 1 + k, ">f4")[:ir]
        for k in range(kmax):
            q[k] = fv.raw(r + 1 + kmax + k, ">f4")[:ir]
        self._raw = (rp, ur, th, ps, t, q)
        self.vobs, self.dp_obs, self.vrmax, self.prmax, self.sn, self.rmn = vobs, dp_obs, vrmax, prmax, sn, rmn

        self.build()

    def build(self):
        ir, kmax = self.IR, self.KMAX
        rp, ur, th, ps, t, q = (a.copy() for a in self._raw)
        count_smth = F(0.0)
        while True:
            th2 = F(th[0, :ir] * th[0, :ir])
            twmax, rwmax = F(1.0e-6), F(0.0)
            for i in range(ir):
                if th2[i] > twmax:
                    twmax, rwmax = th2[i], rp[i]
            twmax = F(np.sqrt(twmax))
            rmax_0 = F(rwmax * F(0.001))
            fact = F(self.vrmax / rmax_0)
            if fact > F(1.1) and twmax > self.vobs:
                w = np.empty(ir, F)
                w[0] = F(F(F(F(2.0) * ps[0]) + ps[1]) / F(3.0))
                w[ir - 1] = 0
                w[1:ir - 1] = F(F(F(ps[:ir - 2] + ps[1:ir - 1]) + ps[2:ir]) / F(3.0))
                ps = w

                def sm(a, two):
                    o = np.empty((kmax, ir), F)
                    a0 = F(F(2.0) * a[:, 0]) if two else a[:, 0]
                    o[:, 0] = F(F(a0 + a[:, 1]) / F(3.0))
                    o[:, ir - 1] = 0
                    o[:, 1:ir - 1] = F(F(F(a[:, :ir - 2] + a[:, 1:ir - 1]) + a[:, 2:ir]) / F(3.0))
                    return o
                ur[:, :ir] = sm(ur, False)
                th[:, :ir] = sm(th, False)
                t = sm(t, True)
                q = sm(q, True)
                count_smth = F(count_smth + F(1.0))
                if count_smth > F(250.0):
                    break
            else:
                break
        # stretch with RMW and ROCI (iparam 2)
        th2 = F(th[0, :ir] * th[0, :ir])
        xxx, rmw1 = F(1.0e-6), F(0.0)
        for i in range(ir):
            if th2[i] > xxx:
                xxx, rmw1 = th2[i], rp[i]
        xxx = F(self.dp_obs / ps[0])
        ps2 = F(ps * xxx)
        big = np.nonzero(np.abs(ps2) > F(50.0))[0]
        if big.size:
            roc1 = rp[big[-1]]
        else:
            # no |ps2| > 50 Pa (e.g. dp_obs = 0: pcen = penv in the TC-vitals). convert_axi_xy.f90 never sets
            # roc1 before this test; with 0 the next lines give roc1 = max(dr/2, 2*rmw1 + 1).
            log(f"  WARNING: bogus vortex has no |ps2| > 50 Pa (dp_obs {float(self.dp_obs):.1f} Pa): "
                "ROCI from the RMW")
            roc1 = F(0.0)
        roc1 = F(roc1 + F(F(0.5) * F(rp[1] - rp[0])))
        roc1 = max(roc1, F(F(F(2.0) * rmw1) + F(1.0)))
        rmw2 = F(self.vrmax * F(1000.0))
        roc2 = F(self.prmax * F(1000.0))
        rmw2 = max(F(F(0.5) * rmw1), min(rmw2, F(F(1.5) * rmw1)))
        roc2 = max(F(F(0.5) * roc1), min(roc2, F(F(1.5) * roc1)))
        ddd = F(F(1.0) / F(F(roc1 * rmw1) * F(roc1 - rmw1)))
        aaa = F(F(F(rmw2 * F(roc1 * roc1)) - F(F(rmw1 * rmw1) * roc2)) * ddd)
        bbb = F(F(F(2.0) * F(F(roc2 * rmw1) - F(roc1 * rmw2))) * ddd)
        lim = F(F(0.05) / self.arad)
        bbb = max(F(-lim), min(bbb, lim))
        aaa = max(F(0.5), min(aaa, F(1.5)))
        rp = F(F(aaa * rp) + F(F(F(0.5) * bbb) * F(rp * rp)))
        # cut-off radius
        if self.rmn is None:
            rmn2 = F(F(F(0.9) * self.prmax) * F(1000.0))
        else:
            rmn1 = F(self.rmn * self.arad)
            if rmn1 < F(F(2.5) * rwmax):
                rmn1 = F(F(2.5) * rwmax)
                self.rmn = F(F(F(2.5) * rwmax) / self.arad)
            rmn2 = F(F(0.5) * F(rmn1 + F(self.vrmax * F(1000.0))))
            rmn2 = max(F(F(F(1.1) * self.prmax) * F(1000.0)), rmn2)
        icut1 = None
        for i in range(1, ir):
            if rp[i - 1] <= rmn2 < rp[i]:
                icut1 = i + 1
        if icut1 is None:
            raise RuntimeError("axisym_xy_new: the cut-off radius is outside the bogus vortex")
        icut1 = min(icut1, ir)
        icut2 = int(F(F(icut1) + F(F(F(1.5) * self.arad) / F(rp[1] - rp[0]))))
        icut2 = min(icut2, ir)
        s = slice(icut2 - 1, ir)
        ps[s] = ps[ir - 1]
        ur[:, s] = 0
        th[:, s] = 0
        t[:, s] = t[:, ir - 1:ir]
        q[:, s] = q[:, ir - 1:ir]
        if icut1 < icut2:
            for i in range(icut1, icut2 + 1):
                co = F(F(icut2 - i) / F(icut2 - icut1))
                co = F(F(co * co) * F(F(3.0) - F(F(2.0) * co)))
                ps[i - 1] = F(F(F(ps[i - 1] - ps[ir - 1]) * co) + ps[ir - 1])
                th[:, i - 1] = F(F(th[:, i - 1] - th[:, ir - 1]) * co)
                t[:, i - 1] = F(F(F(t[:, i - 1] - t[:, ir - 1]) * co) + t[:, ir - 1])
                q[:, i - 1] = F(F(F(q[:, i - 1] - q[:, ir - 1]) * co) + q[:, ir - 1])
        else:
            i = icut1
            ps[i - 1] = F(F(F(ps[i - 1] - ps[ir - 1]) * F(0.0)) + ps[ir - 1])
            th[:, i - 1] = F(F(th[:, i - 1] - th[:, ir - 1]) * F(0.0))
            t[:, i - 1] = F(F(F(t[:, i - 1] - t[:, ir - 1]) * F(0.0)) + t[:, ir - 1])
            q[:, i - 1] = F(F(F(q[:, i - 1] - q[:, ir - 1]) * F(0.0)) + q[:, ir - 1])
        if self.sn == "S":
            th = -th
        self.rp1, self.ur, self.th = rp, ur, th
        self.t, self.q = t, np.maximum(q, F(0.0))                   # q positive-definite (H points)
        # U_2SB, T_2SB, SLP_2SB (IR1 radii, the last zero)
        self.u_2sb = np.zeros((self.KMAX, ir + 1), F)
        self.t_2sb = np.zeros((self.KMAX, ir + 1), F)
        self.slp_2sb = np.zeros(ir + 1, F)
        self.u_2sb[:, :ir] = th[:, :ir]
        self.t_2sb[:, :ir] = t
        self.slp_2sb[:ir] = ps
        log(f"  bogus vortex: {int(count_smth)} smoothing passes, RMW {float(rmw1):.0f} m, ROCI {float(roc1):.0f} m, "
            f"aaa {float(aaa):.5f} bbb {float(bbb):.3e}, cut-off {icut1}-{icut2}")

    def uv(self, vlon, vlat, k=None):
        """U_1, V_1 (kmax, ...) of the vortex at the V points (level k only: (1, ...))."""
        ir = self.IR
        urk, thk = (self.ur, self.th) if k is None else (self.ur[k:k + 1], self.th[k:k + 1])
        rij1 = F(f8(self.arad) * np.sqrt(((vlon.astype(f8) - self.clon) * f8(self.cost)) ** 2
                                         + (vlat.astype(f8) - self.clat) ** 2))
        rp = self.rp1
        cnt = np.searchsorted(rp[:ir], rij1, side="right")
        ok = cnt < ir
        i0 = np.minimum(cnt, ir - 1)
        im = np.maximum(i0 - 1, 0)
        two = cnt >= 1
        with np.errstate(divide="ignore", invalid="ignore"):
            w1 = np.where(two, F(F(rij1 - rp[im]) / F(rp[i0] - rp[im])), F(rij1 / rp[0]))
        w2 = np.where(two, F(F(1.0) - w1), F(0.0))
        vrad = np.where(two, F(F(w1 * urk[:, i0]) + F(w2 * urk[:, im])), F(w1 * urk[:, i0]))
        vtan = np.where(two, F(F(w1 * thk[:, i0]) + F(w2 * thk[:, im])), F(w1 * thk[:, i0]))
        dtx = F(f8(self.cost) * (vlon.astype(f8) - self.clon))
        dty = F(vlat.astype(f8) - self.clat)
        den = F(F(rij1 / self.arad) + F(1.0e-20))
        u = np.where(ok, F(F(F(vrad * dtx) - F(vtan * dty)) / den), F(0.0))
        v = np.where(ok, F(F(F(vrad * dty) + F(vtan * dtx)) / den), F(0.0))
        return u.astype(F), v.astype(F)

    def hfields(self, hlon, hlat):
        """T_1, Q_1 (kmax, ...) of the vortex at the H points."""
        ir = self.IR
        rij2 = F(f8(self.arad) * np.sqrt(((hlon.astype(f8) - self.clon) * f8(self.cost)) ** 2
                                         + (hlat.astype(f8) - self.clat) ** 2))
        rp = self.rp1
        cnt = np.searchsorted(rp[:ir], rij2, side="right")
        ok = cnt < ir
        i0 = np.minimum(cnt, ir - 1)
        im = np.maximum(i0 - 1, 0)
        two = cnt >= 1
        with np.errstate(divide="ignore", invalid="ignore"):
            w1 = np.where(two, F(F(rij2 - rp[im]) / F(rp[i0] - rp[im])), F(1.0))
        w2 = F(F(1.0) - w1)
        out = []
        for a in (self.t, self.q):
            v = np.where(two, F(F(w1 * a[:, i0]) + F(w2 * a[:, im])), a[:, i0])
            out.append(np.where(ok, v, F(0.0)).astype(F))
        return out


class CortMat2:
    """CORT_MAT_2: SLP and temperature correction of the bogus vortex scaled to the pressure drop PS_C1
    (Q_X is used by neither anl_enhance nor anl_bogus). bogus=True: the anl_bogus version (correction
    within the radius where the stream function of the vortex exceeds 0.01)."""

    def __init__(self, vortex, radius2, clon, clat, ps_c1, beta, sn, bogus=False):
        ir1 = len(radius2)
        dst1 = F(F(6.371e6) * PI180)
        self.cost = F(math.cos(clat * float(PI180)))
        self.clon, self.clat = clon, clat
        ff0 = F(float(F(F(2.0) * F(7.292e-5))) * math.sin(clat * float(PI180)))
        rkx1 = F(radius2 * dst1)

        def clamp(w):
            if sn == "N":
                return np.where(w < 0, F(0.0), w).astype(F)
            if sn == "S":
                return np.where(w > 0, F(0.0), w).astype(F)
            return w
        wkx1 = clamp(vortex.u_2sb[1].copy())
        wkx2 = clamp(F(vortex.u_2sb[1] * beta))
        s1, s2 = np.zeros(ir1, F), np.zeros(ir1, F)
        for n in range(ir1 - 2, -1, -1):
            f1 = F(F(F(wkx1[n] / F(rkx1[n] + F(1.0e-20))) + ff0) * wkx1[n])
            s1[n] = F(s1[n + 1] - F(f1 * F(rkx1[n + 1] - rkx1[n])))
            f2 = F(F(F(wkx2[n] / F(rkx1[n] + F(1.0e-20))) + ff0) * wkx2[n])
            s2[n] = F(s2[n + 1] - F(f2 * F(rkx1[n + 1] - rkx1[n])))
        ir_1 = ir1
        if bogus:
            big = np.nonzero(np.abs(s1) > F(0.01))[0]
            ir_1 = int(big[-1]) + 1 if big.size else ir1
        ir_2 = None
        for m in range(ir_1):
            if max(s2[m], s1[m]) > F(-10.0):
                str_m_rat = F(s2[m] / F(s1[m] - F(1.0e-20)))
                ir_2 = m + 1
                break
        if ir_2 is None:
            raise RuntimeError("CORT_MAT_2: no radius with stream function > -10")
        fun1 = np.zeros(ir1, F)
        if ir_2 == 1 and not bogus:
            adj = F(0.0)
        else:
            for m in range(ir_2):
                fun1[m] = F(s2[m] / F(s1[m] - F(1.0e-20)))
            for m in range(ir_2 - 1, ir_1):
                fun1[m] = min(str_m_rat, F(s2[m] / F(s1[m] - F(1.0e-20))))
            adj = F(ps_c1 / F(fun1[0] * vortex.slp_2sb[0]))
        fun1 = F(fun1 * adj)
        self.rpb = F(fun1 * vortex.slp_2sb)
        self.ctmp = F(fun1[None, :] * vortex.t_2sb)
        if bogus:
            self.rpb[ir_1 - 1:] = 0
            self.ctmp[:, ir_1 - 1:] = 0
        self.radius, self.ir_1 = radius2, ir_1

    def weights(self, hlon, hlat):
        rij2 = sq8(((hlon.astype(f8) - self.clon) * f8(self.cost)) ** 2 + (hlat.astype(f8) - self.clat) ** 2)
        r = self.radius
        cnt = np.searchsorted(r[:self.ir_1], rij2, side="right")
        ok = cnt < self.ir_1
        i0 = np.minimum(cnt, self.ir_1 - 1)
        im = np.maximum(i0 - 1, 0)
        with np.errstate(divide="ignore", invalid="ignore"):
            w1 = np.where(cnt >= 1, F(F(rij2 - r[im]) / F(r[i0] - r[im])), F(1.0))
        return ok, cnt >= 1, i0, im, w1, F(F(1.0) - w1)

    def apply(self, wts, v):
        ok, two, i0, im, w1, w2 = wts
        if v.ndim == 1:
            out = np.where(two, F(F(w1 * v[i0]) + F(w2 * v[im])), v[i0])
        else:
            out = np.where(two, F(F(w1 * v[:, i0]) + F(w2 * v[:, im])), v[:, i0])
        return np.where(ok, out, F(0.0)).astype(F)


# ---------------------------------------------------------------- anl_enhance
def anl_enhance(env_new, inp, vitline, flag, param, fix_dir, basin="AL", iflag_cold=0, vi_cloud=0, ithres=0):
    """Enhance the combined vortex of env_new with the bogus vortex; returns (anl, txt), see the module doc."""
    MPI = par.MPI
    t_start = time.time()
    c = comm()
    nproc = c.Get_size()
    ivi_cloud = int(vi_cloud)
    pi = F(F(4.0) * F(math.atan(1.0)))
    rad = F(F(1.0) / F(F(180.0) / pi))
    dst1 = F(F(6.371e6) * rad)

    # ---- storm_env_new: rows of this rank
    g = env_new.grid
    nx, ny, nz, i360 = g.nx, g.ny, g.nz, env_new.i360
    kmx = 121
    rows = env_new.rows
    j0, j1, nr = rows.j0, rows.j1, rows.nr
    pmid1, t1, q1, u1, v1, dzdt = (env_new[n] for n in ("pfull", "t", "q", "u", "v", "w"))
    z1, p1 = env_new["z"], env_new["phalf"]
    hlon, hlat = g.lon, g.lat
    vlon, vlat = hlon, hlat
    eta1, eta2 = g.ak, g.bk
    cl_names = [n.upper() for n in vio.cloud_names(ivi_cloud)]
    clouds = {nm: env_new[nm.lower()] for nm in cl_names}
    pmid2 = pmid1
    log(f"vi_enhance: {nx}x{ny}x{nz}, I360 {i360}, iflag_cold {iflag_cold}, vi_cloud {ivi_cloud}, ithres {ithres}, "
        f"{nproc} ranks; read {time.time() - t_start:.1f}s")

    # SLP, surface T and q of storm_env_new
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
    c101 = inp.full("f10m")
    usc = rows.gather2d(u1[0])
    vsc = rows.gather2d(v1[0])

    # ---- TC vitals, flag_file, parameter
    vt = read_vital(vitline)
    clat_nhc = float(F(F(vt["iclat"]) * F(0.1)))
    clon_nhc = float(F(F(vt["iclon"]) * F(0.1)))
    sn, ew, depth = vt["sn"], vt["ew"], vt["depth"]
    vobs = vobs_tc = vobs_o = F(vt["ivobs"])
    vrmax = max(F(vt["ir_vobs"]), F(19.0))
    psfc_obs = F(F(vt["ipsfc"]) * F(100.0))
    psfc_cls = F(F(vt["ipcls"]) * F(100.0))
    vslp = psfc_obs
    thres = F(F(ithres) * F(100.0))
    prmax = F(vt["irmax"])
    cost = F(math.cos(clat_nhc * float(rad)))
    twmax1, rwmax1, fact_v, psfc_obs = (F(x) for x in flag)
    if ithres != 0:
        rsize = F(40.0) if basin in ("AL", "EP", "CP") else F(50.0)
        if F(vt["ir_vobs"]) <= rsize and vt["ipsfc"] <= 970:
            rmw2, roc2_save = (F(x) for x in param)
            hafs_rmw = F(F(rmw2 * F(111.12)) * cost)
            hafs_roc2 = F(F(roc2_save * F(111.12)) * cost)
            if F(vt["ir_vobs"]) < hafs_rmw:
                if F(hafs_rmw - F(vt["ir_vobs"])) < F(30.0):
                    hafs_rmw = max(hafs_rmw, F(19.0))
                    vrmax, prmax = hafs_rmw, hafs_roc2
                else:
                    vrmax = F(F(vt["ir_vobs"]) + F(30.0))
                    prmax = F(prmax + F(30.0))
                if basin in ("AL", "EP", "CP") and vrmax > rsize:
                    vrmax = rsize
    dp_obs = F(psfc_cls - psfc_obs)
    if sn == "S":
        clat_nhc = -clat_nhc
    if ew == "W":
        clon_nhc = -clon_nhc
    if i360 == 360 and clon_nhc < 0:
        clon_nhc += 360.0

    # ---- storm centre, environment column, max 10-m wind of the combined vortex
    distt = F(((hlon.astype(f8) - clon_nhc) * f8(cost)) ** 2 + (hlat.astype(f8) - clat_nhc) ** 2)
    jctr, ictr = (int(x) for x in np.unravel_index(int(np.argmin(distt)), distt.shape))   # 0-based
    del distt
    psfc_env = F(slp1_full[jctr - 2:jctr + 3, ictr - 2:ictr + 3].min())
    psfc_obs1 = min(F(0.0), F(psfc_obs - psfc_env))
    d_max = F(4.5) if (vobs > F(30.0) and clat_nhc > 30.0) else F(3.5)
    dist = sq8(((vlon.astype(f8) - clon_nhc) * f8(cost)) ** 2 + (vlat.astype(f8) - clat_nhc) ** 2)
    vm2 = F(F(np.sqrt(F(F(usc * usc) + F(vsc * vsc)))) * c101)
    pos = first_max(vm2, dist < d_max)
    if pos is None:
        raise RuntimeError("no surface wind within d_max of the storm centre")
    rmx_d = F(F(1.2) * math.sqrt(((float(vlon[pos]) - clon_nhc) * float(cost)) ** 2 + (float(vlat[pos]) - clat_nhc) ** 2))
    rmx_d = max(min(rmx_d, F(3.5)), F(2.0))
    if vobs > F(30.0) and clat_nhc > 30.0:
        rmx_d = min(rmx_d, F(4.5))
    pos = first_max(vm2, dist < rmx_d)
    vobs = F(vobs_o / F(c101[pos] + F(1.0e-10)))
    vobs = F(vobs + F(0.1))
    rmx_d = F(rmx_d * fact_v)
    vobs1 = F(vobs - twmax1)
    rwmax1 = vrmax
    log(f"  centre (i,j) ({ictr + 1},{jctr + 1}), vrmax {float(vrmax):.2f} prmax {float(prmax):.2f}, RMX_d "
        f"{float(rmx_d):.4f}, vobs1 {float(vobs1):.4f}, SLP1_MEAN {float(slp1_mean):.3f}")

    # ---- the bogus vortex at the storm centre
    if depth == "S":
        nhct = 77
    elif depth == "M":
        nhct = 76
    elif depth == "D" and vobs1 > F(20.0):
        nhct = 75
    elif (depth == "D" and vobs_tc >= F(26.0) and vslp < F(99010.0) and vobs_tc < F(50.0) and ithres != 0
          and (basin not in ("AL", "EP", "CP") or F(vt["ir_vobs"]) > F(10.0))):
        nhct = 75
    else:
        nhct = 77
    if vslp < F(93010.0):
        nhct = 77
    fname = {75: "hafs_storm_deep" if basin in ("AL", "EP", "CP") else "hafs_storm_deep_jtwc",
             76: "hafs_storm_shallow", 77: "hafs_storm_shallow"}[nhct]
    log(f"  bogus vortex file {fname} (fort.{nhct})")
    vx = AxisymVortex(f"{fix_dir}/{fname}", clon_nhc, clat_nhc, vobs1, dp_obs, rwmax1, prmax, sn,
                      0.5 if vslp < F(93010.0) else 0.1)
    clon_new, clat_new = clon_nhc, clat_nhc
    usc1, vsc1 = vx.uv(vlon, vlat, k=0)
    usc1, vsc1 = usc1[0], vsc1[0]
    pcst = vx.pcst
    # beta: the combined 10-m wind reaches the observed one
    uscm, vscm = usc, vsc
    ff = F(F(np.sqrt(F(sqr(F(usc1 + uscm)) + sqr(F(vsc1 + vscm))))) * c101)
    pos = first_max(ff, dist < rmx_d)
    if pos is None:
        raise RuntimeError("no combined surface wind within RMX_d")
    vobs = F(vobs_o / F(c101[pos] + F(1.0e-10)))
    uu11, vv11, uum1, vvm1 = usc1[pos], vsc1[pos], uscm[pos], vscm[pos]
    qq1 = F(F(F(F(uu11 * uu11) + F(vv11 * vv11)) * F(vobs * vobs)) - sqr(F(F(vv11 * uum1) - F(uu11 * vvm1))))
    if qq1 < 0:
        beta = F(0.0)
    else:
        qq = F(np.sqrt(qq1))
        beta = F(F(F(-F(F(uum1 * uu11) + F(vvm1 * vv11))) + qq) / F(F(F(uu11 * uu11) + F(vv11 * vv11)) + F(1.0e-20)))
    beta = max(F(beta * F(1.0)), F(0.0))
    usc2 = F(F(beta * usc1) + uscm)
    vsc2 = F(F(beta * vsc1) + vscm)
    ff = F(F(np.sqrt(F(F(usc2 * usc2) + F(vsc2 * vsc2)))) * c101)
    pos = first_max(ff, dist < rmx_d)
    vmax_1 = ff[pos] if pos is not None else F(0.0)
    log(f"  beta {float(beta):.5f}, vmax_1 {float(vmax_1):.4f}")

    # ---- the bogus SLP/T correction (CORT_MAT_2; storm_sym only fed values anl_enhance overrides)
    pwk = np.ones(kmx, F)
    if iflag_cold == 1 and depth == "M":
        pwk = PW_M.copy()
    if depth == "S" or vt["id"] >= 90:
        pwk = PW_S.copy()
    radius2 = F(vx.rp1 / dst1)
    cm = CortMat2(vx, radius2, clon_new, clat_new, psfc_obs1, beta, sn)
    slp_1 = cm.apply(cm.weights(hlon, hlat), cm.rpb)
    pt_c1 = min(F(0.0), F(slp_1.min()))
    if abs(pt_c1) < F(20.0):
        ps_rat = F(1.0)
    else:
        ps_rat = F(psfc_obs1 / F(pt_c1 - F(1.0e-20)))
    ps_rat = max(min(ps_rat, F(10.0)), F(-10.0))
    if ithres == 0 or (ithres != 1 and vslp >= thres):
        beta_fac = ps_rat
    else:
        beta_fac = beta
        if beta_fac > F(0.8):
            beta_fac = F(F(np.sqrt(beta_fac)) / F(2.0))
    slp_1 = F(slp_1 * beta_fac)
    log(f"  CORT_MAT_2: pt_c1 {float(pt_c1):.2f} ps_rat {float(ps_rat):.5f} beta_fac {float(beta_fac):.5f}")

    # ---- T: the corrected bogus temperature, SLP and surface
    t_1 = F(F(cm.apply(cm.weights(hlon[j0:j1], hlat[j0:j1]), cm.ctmp) * pwk[:, None, None]) * beta_fac)
    slp1 = F(slp1 + slp_1[j0:j1])
    tenv1 = ts1
    ts1 = F(tenv1 + t_1[0])
    q_old = qs1
    esrr = ex(F(F(F(4302.645) * F(ts1 - tenv1)) / F(F(ts1 - F(29.66)) * F(tenv1 - F(29.66)))))
    qs1 = F(q_old + F(F(esrr - F(1.0)) * q_old))
    pmid1, p1, pd1, _ = recompute_p_z(slp1, zs1, ts1, qs1, t1[:1], q1[:1], eta1, eta2)
    pcst1 = F(F(pcst * slp1_mean) / pcst[0])
    pwt = PcstWeights(pmid1.reshape(nz, -1), pcst1)
    tenv = t1.reshape(nz, -1)
    qenv = q1.reshape(nz, -1)
    tn = pwt.add(tenv, t_1.reshape(kmx, -1).astype(f8))
    esrr = ex(F(F(F(4302.645) * F(tn - tenv)) / F(F(tn - F(29.66)) * F(tenv - F(29.66)))))
    q1 = F(qenv + F(F(esrr - F(1.0)) * qenv)).reshape(q1.shape)
    t1 = tn.reshape(t1.shape)
    del t_1, tn, esrr, pwt, tenv, qenv
    ts1 = F(t1[0] + F(F(GAMMA * F(z1[1] - z1[0])) * F(0.5)))
    qs1 = q1[0].copy()
    pmid1, p1, pd1, z1 = recompute_p_z(slp1, zs1, ts1, qs1, t1, q1, eta1, eta2)

    # ---- U, V: the bogus vortex wind (x beta x PW) on the pressure levels of each column
    u_1, v_1 = vx.uv(vlon[j0:j1], vlat[j0:j1])
    u_1 = F(F(u_1 * beta) * pwk[:, None, None])
    v_1 = F(F(v_1 * beta) * pwk[:, None, None])
    pcst2 = F(F(pmid1[0][None] * pcst[:, None, None]) / pcst[0])
    cw = ColWeights(pmid1.reshape(nz, -1), pcst2.reshape(kmx, -1))
    u1 = cw.add(u1.reshape(nz, -1), u_1.reshape(kmx, -1).astype(f8)).reshape(u1.shape)
    v1 = cw.add(v1.reshape(nz, -1), v_1.reshape(kmx, -1).astype(f8)).reshape(v1.shape)
    del u_1, v_1, pcst2, cw
    press1 = F(c.allreduce(float(slp1.min()) if nr else 1.0e20, op=MPI.MIN))
    txt = (vobs_tc, vmax_1, psfc_obs, press1)
    log(f"  final: vmax_obs {float(vobs_tc):.3f} vmax_mod {float(vmax_1):.3f} psfc_obs {float(psfc_obs):.1f} "
        f"psfc_mod {float(press1):.1f}")
    u1[0] = usc2[j0:j1]
    v1[0] = vsc2[j0:j1]

    # ---- clouds and W back to the new hybrid pressures near the storm
    if ivi_cloud >= 1 and nr:
        jj = np.arange(j0, j1)[:, None]
        ii = np.arange(nx)[None, :]
        dx = F(0.02)
        di = F(dx * F(ii - ictr))
        dj = F(dx * F(jj - jctr))
        dis = F(np.sqrt(F(F(di * di) + F(dj * dj))))
        box = (np.abs(jj - jctr) <= 450) & (np.abs(ii - ictr) <= 450)
        tag_c = (dis < F(6.0)) & box
        tag_w = (dis < F(2.0)) & box
        sel = tag_c | tag_w
        if sel.any():
            cw = ColWeights(pmid1[:, sel], pmid2[:, sel])
            for nm in cl_names + ["DZDT"]:
                tag = (tag_w if nm == "DZDT" else tag_c)[sel]
                if not tag.any():
                    continue
                tgt = dzdt if nm == "DZDT" else clouds[nm]
                new = cw.interp(tgt[:, sel])
                sub = tgt[:, sel]
                sub[:, tag] = new[:, tag]
                tgt[:, sel] = sub

    # ---- storm_anl_enhance
    fields = dict(pfull=pmid1, t=t1, q=q1, u=u1, v=v1, w=dzdt, z=z1, phalf=p1)
    fields.update({nm.lower(): clouds[nm] for nm in cl_names})
    log(f"--- vi_enhance completed in {time.time() - t_start:.1f}s ---")
    return vio.ViData(g, rows, fields=fields, i360=i360), txt
