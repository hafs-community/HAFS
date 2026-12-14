"""
HAFS VI anl_combine: put the (size-corrected) storm perturbation into the environment at the observed
position (hafs_vi anl_combine.f90), with MPI.

authors and history:
     -- 2007, Fortran anl_combine.f90 created by Qingfu Liu (NCEP/EMC); revised by Qingfu Liu, Chanh Kieu,
        JungHoon Shin, Chuan-Kai Wang (2013-2025)
     -- 202611, Python version created by Yonghui Weng (numpy + mpi4py)

Python port of hafs_tools_vi_anl_combine.x (anl_combine.f90, split_sym_asy.f90, correct_mat.f90 CORT_MAT_1,
interp_coef_agrid.f90):

    res = anl_combine(env, inp, pert, sym, vitline, trak_lines, basin="AL", igfs_flag=0, initopt=0,
                      vi_cloud=2, domsize=45)

env: split's environment (vi_io.ViData; its fields are changed in place and returned), inp: the VI input the
perturbation came from (f10m; the clouds of the cycled HAFS), pert and sym: anl_pert's smoothed
vi_io.StormPert and vi_io.StormSym, trak_lines: split's trak.atcfunix.tmp lines.
Returns a CombineResult: weak = False: state is the VI analysis (storm_anl_combine), txt its storm_txt
values; weak = True (the combined vortex is weaker than observed, initopt 0): state is the environment with
the vortex for anl_enhance (storm_env_new), flag and param the values of flag_file and parameter.
anl_combine.f90 is built with 4-byte default reals (-fp-model precise, no FMA): the computation is
float32 here, with the REAL(8) variables (storm centres, WRK1..3, ...) float64 as there.
Every rank holds rows j0:j1 of the 3-D fields; the storm box work (the perturbation at the new
position) is done by the rank holding the target rows, from the source window of its own targets;
the cloud relocation is done per level slab (vi_io.rows_to_levels on the region around the storm).
"""

import math
import time
from dataclasses import dataclass, replace

import numpy as np
from scipy.spatial import cKDTree

from . import parallel as par
from . import vi_io as vio
from .vi_io import comm, levels_to_rows, rows_to_levels
from .vi_split import level_count

F = np.float32
f8 = np.float64
GAMMA, G, RD, D608 = F(6.5e-3), F(9.8), F(287.05), F(0.608)
COEF3 = F(F(RD * GAMMA) / G)
COEF2 = F(F(1.0) / COEF3)
PI = F(F(4.0) * F(math.atan(1.0)))
PI180 = F(PI / F(180.0))
CLOUD_NAMES = ["QC", "QR", "QI", "QS", "QG", "NCI", "NCR"]


def log(msg):
    par.log(msg)


# ---------------------------------------------------------------- float32 intrinsics
def lg(x):
    """ALOG of REAL(4) (correctly rounded)."""
    return F(np.log(np.asarray(x, f8)))


def ex(x):
    return F(np.exp(np.asarray(x, f8)))


def pw(x, c):
    return F(np.power(np.asarray(x, f8), f8(c)))


def sqr(x):
    """x**2 of REAL(4) (x*x: no pow, no spurious floating-point flags of numpy's scalar power)."""
    return F(x * x)


def sq8(x):
    """SQRT of a REAL(8) expression stored in a REAL(4) variable."""
    return F(np.sqrt(np.asarray(x, f8)))


def cos4(x):
    return F(math.cos(float(x)))


def sin4(x):
    return F(math.sin(float(x)))


def ival(s):
    s = s.strip()
    return int(s) if s else 0


# ---------------------------------------------------------------- grids (interp_coef_agrid.f90)
def rtll(tlmd, tphd, tlm0d, tph0d):
    """rotated -> earth lon/lat (REAL(8); pi is the REAL(4) literal of the Fortran)."""
    dtr = float(F(3.14159265358979323846)) / 180.0
    tph0 = tph0d * dtr
    ctph0, stph0 = math.cos(tph0), math.sin(tph0)
    tlm, tph = tlmd * dtr, tphd * dtr
    stph, ctph, ctlm, stlm = np.sin(tph), np.cos(tph), np.cos(tlm), np.sin(tlm)
    xx = np.clip(stph0 * ctph * ctlm + ctph0 * stph, -1.0, 1.0)
    aph = np.arcsin(xx)
    cph = np.cos(aph)
    xx = np.clip((ctph0 * ctph * ctlm - stph0 * stph) / cph, -1.0, 1.0)
    xx = np.arccos(xx) / dtr
    yy = ctph * stlm / cph
    xx = np.where(yy < 0, -np.abs(xx), np.abs(xx))           # SIGN (nominus0)
    almd = tlm0d + xx
    almd = np.where(almd > 180.0, almd - 360.0, almd)
    almd = np.where(almd < -180.0, almd + 360.0, almd)
    return almd, aph / dtr


def tll(almd, aphd, tph0d, tlm0d):
    """earth -> rotated lon/lat: REAL(4) arguments, REAL(8) results."""
    if tlm0d == 0.0 and tph0d == 0.0:
        return almd.astype(f8), aphd.astype(f8)
    dtr = f8(F(F(3.141592654) / F(180.0)))
    tph0 = f8(tph0d) * dtr
    ctph0, stph0 = math.cos(tph0), math.sin(tph0)
    relm = F(almd - tlm0d).astype(f8) * dtr
    srlm, crlm = np.sin(relm), np.cos(relm)
    aph = aphd.astype(f8) * dtr
    sph, cph = np.sin(aph), np.cos(aph)
    cc = cph * crlm
    anum = cph * srlm
    denom = ctph0 * cc + stph0 * sph
    return np.arctan2(anum, denom) / dtr, np.arcsin(ctph0 * sph - stph0 * cc) / dtr


def g2t2h(hlat, hlon, dlmd, dphd, wbd, sbd, clat, clon):
    """G2T2H_AGRID: source indices (1-based, corners 1..4 on the last axis) and bilinear weights."""
    x, y = tll(hlon, hlat, clat, clon)
    xi = (x - f8(wbd)) / f8(dlmd) + 1.0
    yi = (y - f8(sbd)) / f8(dphd) + 1.0
    xi = np.where(np.abs(xi - 1.0) < 0.005, 1.0, xi)
    yi = np.where(np.abs(yi - 1.0) < 0.005, 1.0, yi)
    i1 = np.trunc(xi).astype(np.int64)
    j1 = np.trunc(yi).astype(np.int64)
    xf, yf = xi - i1, yi - j1
    ii = np.stack([i1, i1 + 1, i1, i1 + 1], -1)
    jj = np.stack([j1, j1, j1 + 1, j1 + 1], -1)
    w = np.stack([(1 - xf) * (1 - yf), xf * (1 - yf), (1 - xf) * yf, xf * yf], -1).astype(F)
    return ii, jj, w


def wsum4(w, v):
    """((w1*v1 + w2*v2) + w3*v3) + w4*v4 in REAL(4); w (..., 4), v (..., 4)."""
    return F(F(F(F(w[..., 0] * v[..., 0]) + F(w[..., 1] * v[..., 1])) + F(w[..., 2] * v[..., 2]))
             + F(w[..., 3] * v[..., 3]))


# ---------------------------------------------------------------- split_sym_asy.f90
def find_wt1(ud, vd, glon2, glat2, clon_new, clat_new):
    """FIND_WT1: mean tangential wind on 100 circles (24 points, inverse-distance means of the grid points
    closer than one grid length); returns TWM(101), RWM(101)."""
    ir, it, ddr = 100, 24, F(0.1)
    pi = F(F(math.asin(1.0)) * F(2.0))
    rad = F(pi / F(180.0))
    cost = F(math.cos(clat_new * float(rad)))
    jx, ix = ud.shape
    ix2, jx2 = ix // 2, jx // 2
    dds = F(sqr(F(F(glon2[jx2 - 1, ix2] - glon2[jx2 - 1, ix2 - 1]) * cost))
            + sqr(F(glat2[jx2, ix2 - 1] - glat2[jx2 - 1, ix2 - 1])))
    lon8, lat8 = glon2.ravel().astype(f8), glat2.ravel().astype(f8)
    tree = cKDTree(np.column_stack([lon8 * float(cost), lat8]))
    rq = math.sqrt(float(dds)) * 1.05 + 1.0e-9
    udf, vdf = ud.ravel(), vd.ravel()
    wtm = np.zeros(ir, F)
    wtm2 = np.zeros((ir, it), F)
    for jl in range(1, ir + 1):
        wts = F(0.0)
        dr = F(F(jl) * ddr)
        for il in range(1, it + 1):
            dd = F(F((il - 1) * 15) * rad)
            tlon = clon_new + f8(F(dr * cos4(dd)))
            tlat = clat_new + f8(F(dr * sin4(dd)))
            cand = np.array(sorted(tree.query_ball_point([tlon * float(cost), tlat], rq)), np.int64)
            u1 = v1 = sum1 = F(0.0)
            if cand.size:
                dist = F(((lon8[cand] - tlon) * f8(cost)) ** 2 + (lat8[cand] - tlat) ** 2)
                for n in np.nonzero(dist < dds)[0]:
                    dist1 = F(F(1.0) / F(F(np.sqrt(dist[n])) + F(1.0e-20)))
                    sum1 = F(sum1 + dist1)
                    u1 = F(u1 + F(udf[cand[n]] * dist1))
                    v1 = F(v1 + F(vdf[cand[n]] * dist1))
            ut = F(u1 / F(sum1 + F(1.0e-20)))
            vt = F(v1 / F(sum1 + F(1.0e-20)))
            wt = F(F(-F(sin4(dd) * ut)) + F(cos4(dd) * vt))
            wts = F(wts + wt)
            wtm2[jl - 1, il - 1] = wt
        wtm[jl - 1] = F(wts / F(24.0))
    if clat_new < 0:
        wtm = -wtm
    tx, rrx = F(-10000000.0), F(0.0)
    for kl in range(1, ir + 1):
        if wtm[kl - 1] >= tx:
            tx, rrx = wtm[kl - 1], F(F(kl) * ddr)
    twm = np.zeros(ir + 1, F)
    rwm = np.zeros(ir + 1, F)
    twm[:ir] = wtm
    rwm[:ir] = F(np.arange(1, ir + 1, dtype=F) * ddr)
    twm[ir], rwm[ir] = tx, rrx
    return twm, rwm


def split_sym_asy(ud, vd, glon, glat, clon_new, clat_new):
    """Split_Sym_Asy (one level): symmetric wind US, VS and TWMAX, RWMAX."""
    ir, ddr = 100, F(0.1)
    pi = F(F(4.0) * F(math.atan(1.0)))
    cost = F(math.cos(clat_new * float(F(pi / F(180.0)))))
    rwm0 = F(np.arange(1, ir + 1, dtype=F) * ddr)
    rij = sq8(((glon.astype(f8) - clon_new) * f8(cost)) ** 2 + (glat.astype(f8) - clat_new) ** 2)
    cnt = np.searchsorted(rwm0, rij, side="right")            # first N with RWM(N) > RIJ is cnt+1
    twm, rwm = find_wt1(ud, vd, glon, glat, clon_new, clat_new)
    ok = cnt < ir
    i0 = np.minimum(cnt, ir - 1)
    im = np.maximum(i0 - 1, 0)
    with np.errstate(divide="ignore", invalid="ignore"):
        w1 = np.where(cnt >= 1, F(F(rij - rwm0[im]) / F(rwm0[i0] - rwm0[im])), F(rij / rwm0[0]))
    w2 = np.where(cnt >= 1, F(F(1.0) - w1), F(0.0))
    utt = np.where(cnt >= 1, F(F(w1 * twm[i0]) + F(w2 * twm[im])), F(w1 * twm[i0]))
    dtx = F(glon.astype(f8) - clon_new)
    dty = F(glat.astype(f8) - clat_new)
    den = F(rij + F(1.0e-20))
    us = np.where(ok, F(F(-F(utt * dty)) / den), F(0.0))
    vs = np.where(ok, F(F(utt * dtx) / den), F(0.0))
    return us, vs, twm[ir], rwm[ir]


# ---------------------------------------------------------------- correct_mat.f90 CORT_MAT_1
class CortMat:
    """CORT_MAT_1: the axisymmetric correction of the stretched vortex, SLP_X and T_X on the H grid
    (Q_X is not used by anl_combine)."""

    def __init__(self, sym, nz, beta, aaa, bbb, sn, clat_in):
        dst1 = F(F(6.371e6) * PI180)
        self.cost = F(math.cos(clat_in * float(PI180)))
        radius, ir_1 = sym.radius, sym.ir_1
        ir1, kmx = len(radius), sym.u_2s1.shape[0]
        self.clon, self.clat = sym.clon, sym.clat
        u_2s1, t_2s, slp_2s = sym.u_2s1, sym.t_2s, sym.slp_2s[0]
        cft, pw_ = sym.cft, sym.pw
        ff0 = F(float(F(F(2.0) * F(7.292e-5))) * math.sin(self.clat * float(PI180)))
        rkx1 = F(radius * dst1)
        if abs(bbb) < F(1.0e-4):
            radius1 = F(aaa * radius)
        else:
            radius1 = F(F(aaa * radius) + F(F(F(0.5) * bbb) * F(radius * radius)))
        rkx2 = F(radius1 * dst1)

        def clamp(w):
            if sn == "N":
                return np.where(w < 0, F(0.0), w).astype(F)
            if sn == "S":
                return np.where(w > 0, F(0.0), w).astype(F)
            return w
        wkx1 = clamp(u_2s1[1].copy())
        wkx2 = clamp(F(u_2s1[1] * beta))

        def stream(w, rk):
            s = np.zeros(ir1, F)
            for n in range(ir1 - 2, -1, -1):
                force = F(F(F(w[n] / F(rk[n] + F(1.0e-20))) + ff0) * w[n])
                s[n] = F(s[n + 1] - F(force * F(rk[n + 1] - rk[n])))
            return s
        strm1, strm2 = stream(wkx1, rkx1), stream(wkx2, rkx2)
        strm3 = np.zeros(ir1, F)
        jst1 = 0
        for j in range(ir1):
            if F(radius1[0] - radius[j]) >= 0:
                strm3[j] = strm2[0]
                jst1 = j + 1
        for j in range(jst1, ir1):
            for n in range(1, ir1):
                if F(radius1[n] - radius[j]) >= 0:
                    wt11 = F(F(radius[j] - radius1[n - 1]) / F(radius1[n] - radius1[n - 1]))
                    strm3[j] = F(F(wt11 * strm2[n]) + F(F(F(1.0) - wt11) * strm2[n - 1]))
                    break
        strm2 = strm3
        ir_2 = None
        for m in range(ir_1):
            if max(strm2[m], strm1[m]) > F(-10.0):
                str_m_rat = F(strm2[m] / F(strm1[m] - F(1.0e-20)))
                ir_2 = m + 1
                break
        if ir_2 is None:
            raise RuntimeError("CORT_MAT_1: no radius with stream function > -10")
        fun1 = np.zeros(ir1, F)
        for m in range(ir_2):
            fun1[m] = F(F(cft[m] * strm2[m]) / F(strm1[m] - F(1.0e-20)))
        for m in range(ir_2 - 1, ir_1):
            fun1[m] = F(cft[m] * min(str_m_rat, F(strm2[m] / F(strm1[m] - F(1.0e-20)))))
        m = slice(0, ir_1)
        rpb = np.zeros(ir1, F)
        rpb[m] = F(fun1[m] * slp_2s[m])
        rpb[m] = F(rpb[m] - F(F(cft[m] * slp_2s[m]) * beta))
        rtmp = np.zeros((nz, ir1), F)
        for k in range(1, nz + 1):
            k1 = 2 * k
            if k1 <= 121:
                rtmp[k - 1, m] = F(fun1[m] * t_2s[k1 - 1, m])
                rtmp[k - 1, m] = F(rtmp[k - 1, m] - F(F(cft[m] * t_2s[k1 - 1, m]) * beta))
        ctmp = np.zeros((kmx, ir1), F)
        kmx1 = kmx - 1
        ctmp[0, m] = rtmp[0, m]
        ctmp[kmx - 1, m] = rtmp[nz - 1, m]
        for k in range(2, kmx1 + 1, 2):
            ctmp[k - 1, m] = rtmp[k // 2 - 1, m]
        for k in range(3, kmx1, 2):
            k1 = (k - 1) // 2
            ctmp[k - 1, m] = F(F(0.5) * F(rtmp[k1 - 1, m] + rtmp[k1, m]))
        ctmp[:, m] = F(ctmp[:, m] * pw_[:, None])
        self.radius, self.ir_1, self.rpb, self.ctmp = radius, ir_1, rpb, ctmp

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
        """value of the radial profile v (ir1,) or (kmx, ir1) at the points of wts."""
        ok, two, i0, im, w1, w2 = wts
        if v.ndim == 1:
            out = np.where(two, F(F(w1 * v[i0]) + F(w2 * v[im])), v[i0])
            return np.where(ok, out, F(0.0)).astype(F)
        out = np.where(two, F(F(w1 * v[:, i0]) + F(w2 * v[:, im])), v[:, i0])
        return np.where(ok, out, F(0.0)).astype(F)


# ---------------------------------------------------------------- vertical
def eta_levels(ps, ak, bk):
    """get_eta_level (4-byte reals): ps (...) -> PMID (nz, ...) and P (nz+1, ...), bottom up."""
    shp = ps.shape
    p = ps.reshape(1, -1)
    ph = F(ak[:, None] + F(bk[:, None] * p))
    ph[0] = ak[0]
    pf = np.empty((len(ak) - 1, p.shape[1]), F)
    if ak[0] > F(1.0e-8):
        pf[0] = F(F(ph[1] - ph[0]) / lg(F(ph[1] / ph[0])))
    else:
        kappa = F(F(287.05) / F(1004.6))
        pf[0] = F(F(F(ph[1] - ph[0]) * kappa) / F(kappa + F(1.0)))
    pf[1:] = F(F(ph[2:] - ph[1:-1]) / lg(F(ph[2:] / ph[1:-1])))
    return (np.ascontiguousarray(pf[::-1]).reshape((len(ak) - 1,) + shp),
            np.ascontiguousarray(ph[::-1]).reshape((len(ak),) + shp))


def recompute_p_z(slp1, zs1, ts1, qs1, t1, q1, eta1, eta2):
    """surface pressure from SLP, the hybrid pressures and the heights (as after each insertion)."""
    tsfc = F(ts1 * F(F(1.0) + F(D608 * qs1)))
    a = F(F(GAMMA * zs1) / tsfc)
    psfc = F(slp1 / pw(F(F(1.0) + a), COEF2))
    pmid1, p1 = eta_levels(psfc, eta1, eta2)
    nz = t1.shape[0]
    z1 = np.empty((nz + 1,) + zs1.shape, F)
    z1[0] = zs1
    lp = lg(p1)
    for l in range(1, nz + 1):
        z1[l] = F(z1[l - 1] + F(F(F(F(t1[l - 1] * F(F(q1[l - 1] * F(0.608)) + F(1.0))) * F(287.04))
                                  * F(lp[l - 1] - lp[l])) / G))
    return pmid1, p1, psfc, z1


class PcstWeights:
    """Position of pressures p (n, m) in the pressure levels PCST (CYC_877 rule)."""

    def __init__(self, p, pcst):
        kmx = len(pcst)
        cnt = np.searchsorted(-pcst, -p, side="right")          # number of PCST >= p
        self.k = np.clip(cnt, 1, kmx - 1) - 1
        lpc = lg(pcst)
        self.w = F(F(lg(p) - lpc[self.k]) / F(lpc[self.k + 1] - lpc[self.k]))
        self.w1m = F(F(1.0) - self.w)
        self.below = p >= pcst[0]
        self.above = p <= pcst[kmx - 1]

    def add(self, base, wrk):
        """base + WRK interpolated: REAL(4) base, REAL(8) wrk (kmx, m) -> REAL(4) (n, m)."""
        lo = np.take_along_axis(wrk, self.k, 0)
        hi = np.take_along_axis(wrk, self.k + 1, 0)
        b = base.astype(f8)
        v = (b + lo * self.w1m.astype(f8)) + hi * self.w.astype(f8)
        v = np.where(self.below, b + wrk[0][None], np.where(self.above, b + wrk[-1][None], v))
        return F(v)

    def interp(self, val):
        """REAL(4) val (kmx, ...) on PCST at p: val(K) + (val(K+1) - val(K))*W."""
        lo = np.take_along_axis(val, self.k, 0)
        hi = np.take_along_axis(val, self.k + 1, 0)
        v = F(lo + F(F(hi - lo) * self.w))
        return np.where(self.below, val[0][None], np.where(self.above, val[-1][None], v)).astype(F)


def count_ge(lev, p):
    """Per column: the number of levels lev[:, c] >= p[n, c]; lev (nl, m) decreasing, p (n, m), positive
    float32 (exact: the float32 bit patterns, column-offset, are searched as int64 keys)."""
    nl, m = lev.shape
    off = np.arange(m, dtype=np.int64)[:, None] << 32
    keys = (np.ascontiguousarray(lev[::-1].T, F).view(np.int32).astype(np.int64) + off).ravel()
    pk = np.ascontiguousarray(p.T, F).view(np.int32).astype(np.int64) + off
    lt = np.searchsorted(keys, pk.ravel(), side="left").reshape(m, -1) - np.arange(m)[:, None] * nl
    return (nl - lt).T


class ColWeights(PcstWeights):
    """PcstWeights with levels varying by column: lev (kmx, m) decreasing, p (n, m)."""

    def __init__(self, p, lev):
        kmx = lev.shape[0]
        cnt = count_ge(lev, p)
        self.k = np.clip(cnt, 1, kmx - 1) - 1
        ll = lg(lev)
        l0 = np.take_along_axis(ll, self.k, 0)
        self.w = F(F(lg(p) - l0) / F(np.take_along_axis(ll, self.k + 1, 0) - l0))
        self.w1m = F(F(1.0) - self.w)
        self.below = p >= lev[0][None]
        self.above = p <= lev[kmx - 1][None]


def hyb_to_pcst(fields, pm, pcst):
    """CYC_14: fields (nz, ...) on the hybrid pressures pm (nz, ...) -> (kmx, ...) on PCST."""
    nz = pm.shape[0]
    kmx = len(pcst)
    cnt = level_count(pm, pcst)                                 # number of n with pm[n] >= pcst[k]
    lpm = lg(pm)
    lpc = lg(pcst)
    out = [np.empty((kmx,) + pm.shape[1:], F) for _ in fields]
    for k in range(kmx):
        n = (np.clip(cnt[k], 1, nz - 1) - 1).astype(np.intp)[None]
        l0 = np.take_along_axis(lpm, n, 0)[0]
        w = F(F(lpc[k] - l0) / F(np.take_along_axis(lpm, n + 1, 0)[0] - l0))
        below = pcst[k] >= pm[0]
        above = pcst[k] <= pm[nz - 1]
        for f, o in zip(fields, out):
            v0 = np.take_along_axis(f, n, 0)[0]
            v1 = np.take_along_axis(f, n + 1, 0)[0]
            o[k] = np.where(below, f[0], np.where(above, f[nz - 1], F(v0 + F(F(v1 - v0) * w))))
    return out


# ---------------------------------------------------------------- cloud relocation
def disc_dist(nj, ni):
    """sqrt((dx*i)**2 + (dy*j)**2) in REAL(4), offsets -nj..nj, -ni..ni (dx = dy = 0.02)."""
    dx = F(0.02)
    dj = F(dx * F(np.arange(-nj, nj + 1)))
    di = F(dx * F(np.arange(-ni, ni + 1)))
    return F(np.sqrt(F(F(di[None, :] * di[None, :]) + F(dj[:, None] * dj[:, None]))))


def relocate(val, src, ctr, cst, irange, maxsmth, n_smth, smooth_always):
    """relocation / relocation_hafs of one level slab (val modified in place; src = val or the HAFS field):
    the disc of radius irange*0.02 around cst moves to ctr, then the ring smoothing and N_smth 9-point passes."""
    dx = F(0.02)
    rng = F(F(irange) * dx)
    jc, ic = ctr
    js, is_ = cst
    d = disc_dist(irange, irange)
    inside = d < rng
    tc = src[js - irange:js + irange + 1, is_ - irange:is_ + irange + 1].copy()
    blk = val[jc - irange:jc + irange + 1, ic - irange:ic + irange + 1]
    blk[inside] = tc[inside]
    if smooth_always or ctr != cst:
        r = irange + 27
        dr = disc_dist(r, r)
        ring = (dr <= F(rng + F(0.5))) & (dr >= F(rng - F(0.5)))
        for _ in range(maxsmth):
            t = val[jc - r - 1:jc + r + 2, ic - r - 1:ic + r + 2].copy()
            s = (t[:-2, 1:-1] + t[:-2, 2:] + t[:-2, :-2] + t[1:-1, 1:-1] + t[1:-1, 2:] + t[1:-1, :-2]
                 + t[2:, 1:-1] + t[2:, 2:] + t[2:, :-2])
            sub = val[jc - r:jc + r + 1, ic - r:ic + r + 1]
            sub[ring] = F(s / F(9.0))[ring]
    for _ in range(max(n_smth, 0)):
        t = val[jc - irange - 1:jc + irange + 2, ic - irange - 1:ic + irange + 2].copy()
        s = (t[:-2, :-2] + t[:-2, 1:-1] + t[:-2, 2:] + t[1:-1, :-2] + t[1:-1, 1:-1] + t[1:-1, 2:]
             + t[2:, :-2] + t[2:, 1:-1] + t[2:, 2:])
        val[jc - irange:jc + irange + 1, ic - irange:ic + irange + 1] = F(s / F(9.0))


class _SubRows:
    """The rows r0:r1 (and nx columns) of a Rows decomposition, for rows_to_levels/levels_to_rows."""

    def __init__(self, rows, r0, r1, nx):
        self.nx, self.ny = nx, r1 - r0
        self.nproc, self.rank = rows.nproc, rows.rank
        self.bounds = [(min(max(a, r0), r1) - r0, min(max(b, r0), r1) - r0) for a, b in rows.bounds]
        self.j0, self.j1 = self.bounds[self.rank]
        self.nr = self.j1 - self.j0


class CloudRelocation:
    """Clouds and W of the storm on the pressure levels PCST, relocated from the old centre (icst, jcst) to the
    new one (ictr, jctr) and put back on the hybrid levels near it (anl_combine and anl_bogus: findlev,
    relocation[_hafs], smooth; nloop). Centres are 1-based; the work is on the region around both centres:
    the rows of this rank there (rows g0:g1, columns c0:c1; local rows lr0:lr1), level slabs for the
    relocation (rows_to_levels)."""

    def __init__(self, rows, nx, ny, ictr, jctr, icst, jcst, irange, iwrange, pcst):
        self.rows, self.irange, self.iwrange, self.pcst = rows, irange, iwrange, pcst
        self.nx, self.ny = nx, ny
        self.ictr, self.jctr, self.icst, self.jcst = ictr, jctr, icst, jcst
        self.rr = [jctr - 1 - 450, jctr - 1 + 451]
        self.cc = [ictr - 1 - 450, ictr - 1 + 451]
        need_r = [min(jctr - 1 - irange - 29, jcst - 1 - irange), max(jctr - 1 + irange + 30, jcst + irange)]
        need_c = [min(ictr - 1 - irange - 29, icst - 1 - irange), max(ictr - 1 + irange + 30, icst + irange)]
        if need_r[0] < 0 or need_c[0] < 0 or need_r[1] > ny or need_c[1] > nx:
            raise RuntimeError("cloud relocation region outside the domain")
        self.r0, self.r1 = max(0, min(self.rr[0], need_r[0])), min(ny, max(self.rr[1], need_r[1]))
        self.c0, self.c1 = max(0, min(self.cc[0], need_c[0])), min(nx, max(self.cc[1], need_c[1]))
        self.sub = _SubRows(rows, self.r0, self.r1, self.c1 - self.c0)
        self.g0, self.g1 = self.sub.j0 + self.r0, self.sub.j1 + self.r0
        self.lr0, self.lr1 = self.g0 - rows.j0, self.g1 - rows.j0
        self.p, self.p2, self.nslabs = {}, None, 0

    def _reg(self, a):
        return a[:, self.lr0:self.lr1, self.c0:self.c1]

    def to_pcst(self, fields, pm, fields2=None, pm2=None):
        """fields: name -> rows of this rank (nz, nr, nx) on the hybrid pressures pm (DZDT is W);
        fields2/pm2 (cycled HAFS, relocation_hafs): the same for rows g0:g1 only."""
        names = list(fields)
        self.p = dict(zip(names, hyb_to_pcst([self._reg(fields[n]) for n in names], self._reg(pm), self.pcst)))
        if fields2 is not None:
            c0, c1 = self.c0, self.c1
            self.p2 = dict(zip(names, hyb_to_pcst([fields2[n][:, :, c0:c1] for n in names], pm2[:, :, c0:c1],
                                                  self.pcst)))

    def relocate(self, n_smth, hafs=False):
        MPI = par.MPI
        kmx, irange, iwrange = len(self.pcst), self.irange, self.iwrange
        sub, r0, c0 = self.sub, self.r0, self.c0
        # findlev: levels of the clouds around the old centre
        bj0, bj1 = max(self.jcst - 1 - irange, self.g0), min(self.jcst + irange, self.g1)
        bi0, bi1 = self.icst - 1 - irange - c0, self.icst + irange - c0

        def lmax(nm):
            if bj0 >= bj1:
                return np.full(kmx, -np.inf, f8)
            return self.p[nm][:, bj0 - self.g0:bj1 - self.g0, bi0:bi1].max(axis=(1, 2)).astype(f8)
        mx = np.stack([lmax(nm) for nm in ("QI", "QS", "QG", "QC")])
        comm().Allreduce(MPI.IN_PLACE, mx, op=MPI.MAX)
        has = mx > float(F(1.0e-7))

        def last(a_):
            k_ = np.nonzero(a_)[0]
            return int(k_[-1]) + 1 if k_.size else 0

        def first(a_):
            k_ = np.nonzero(a_)[0]
            return int(k_[0]) + 1 if k_.size else kmx + 1
        nk, nice, isnow, meltlev, nqc = last(has[0]), first(has[0]), last(has[1]), first(has[2]), last(has[3])
        nqr = 1
        dp = np.abs(self.pcst.astype(F) - F(10000.0))
        n100, best = kmx, F(1.0e20)
        for k in range(kmx, 0, -1):
            if dp[k - 1] < best:
                best, n100 = dp[k - 1], k
        calls = [("QR", nqr, nqc, irange, 5), ("QC", nqr, nqc, irange, 5), ("QS", meltlev, isnow, irange, 5),
                 ("QG", meltlev, isnow, irange, 5), ("QI", nice, nk, irange, 10), ("NCR", nqr, nqc, irange, 5),
                 ("NCI", nice, nk, irange, 10), ("DZDT", 1, n100, iwrange, 5)]
        calls = [cl for cl in calls if cl[0] in self.p]
        log(f"  findlev: nk {nk} nice {nice} isnow {isnow} meltlev {meltlev} nqr {nqr} nqc {nqc} n100 {n100}")
        # itag: the discs that were relocated (in region coordinates)
        nyr, nxr = self.r1 - r0, self.c1 - c0
        ctr = (self.jctr - 1 - r0, self.ictr - 1 - c0)
        cst = (self.jcst - 1 - r0, self.icst - 1 - c0)
        jg, ig = np.arange(nyr), np.arange(nxr)

        def disc(cen, irg):
            dx_ = F(0.02)
            dj = F(dx_ * F(jg - cen[0]))
            di = F(dx_ * F(ig - cen[1]))
            d_ = F(np.sqrt(F(F(di[None, :] * di[None, :]) + F(dj[:, None] * dj[:, None]))))
            return d_ <= F(F(F(irg) * dx_) + F(0.5))
        self.itag_c = np.zeros((nyr, nxr), bool)
        self.itag_w = np.zeros((nyr, nxr), bool)
        slabs = []
        for nm, na, nb, irg, msm in calls:
            if na > nb:
                continue
            tag = self.itag_w if nm == "DZDT" else self.itag_c
            tag |= disc(ctr, irg)
            if not hafs:
                tag |= disc(cst, irg)
            slabs += [(nm, k, irg, msm) for k in range(na - 1, nb)]
        self.nslabs = len(slabs)
        # level slabs of the region -> ranks, relocation, back
        if slabs:
            def stacked(p):
                if sub.nr:
                    return np.stack([p[nm][k] for nm, k, _, _ in slabs])
                return np.empty((len(slabs), 0, nxr), F)
            lev, (f0, f1) = rows_to_levels(sub, stacked(self.p))
            lev2 = rows_to_levels(sub, stacked(self.p2))[0] if hafs else lev
            for n in range(f1 - f0):
                nm, k, irg, msm = slabs[f0 + n]
                relocate(lev[n], lev2[n], ctr, cst, irg, msm, n_smth, hafs)
            back = levels_to_rows(sub, lev, len(slabs))
            for n, (nm, k, _, _) in enumerate(slabs):
                self.p[nm][k] = back[n]
        self.p2 = None
        # the box of the final interpolation (ictr +- 450)
        boxm = np.zeros((nyr, nxr), bool)
        boxm[max(self.rr[0], 0) - r0:min(self.rr[1], self.ny) - r0,
             max(self.cc[0], 0) - c0:min(self.cc[1], self.nx) - c0] = True
        self.itag_c &= boxm
        self.itag_w &= boxm

    def put(self, pm_new, targets):
        """nloop: targets (name -> rows of this rank, modified) from the relocated fields at the pressures
        pm_new, where relocated."""
        sub = self.sub
        if sub.nr == 0:
            return
        lc, lw = self.itag_c[sub.j0:sub.j1], self.itag_w[sub.j0:sub.j1]
        if not (lc.any() or lw.any()):
            return
        pw_ = PcstWeights(self._reg(pm_new), self.pcst)
        for nm, pv in self.p.items():
            tag = lw if nm == "DZDT" else lc
            if tag.any():
                reg = self._reg(targets[nm])
                reg[:, tag] = pw_.interp(pv)[:, tag]


# ---------------------------------------------------------------- inputs
def read_vital(line):
    """A TC-vitals line (FORMAT 5x,I2,26x,I3,A1,I5,A1,9x,I4,1x,I4,1x,I4,I3,I4,4I5,1x,A1)."""
    L = line.rstrip("\n").ljust(95)
    iv = lambda a, b: ival(L[a - 1:b])
    return dict(id=iv(6, 7), iclat=iv(34, 36), sn=L[36], iclon=iv(38, 42), ew=L[42], ipsfc=iv(53, 56),
                ipcls=iv(58, 61), irmax=iv(63, 66), ivobs=iv(67, 69), ir_vobs=iv(70, 73),
                ir_v4=[iv(74 + 5 * n, 78 + 5 * n) for n in range(4)], depth=L[94])


def read_trak_r34(lines, basin, num, itim, vobs):
    """R34 of the model track (trak.atcfunix.tmp lines) at hour itim (FORMAT 65 of anl_combine): (VMX06,
    R34modm)."""
    vmx06, r34modm = F(-999.0), F(0.0)
    for line in lines:
        L = line.rstrip("\n").ljust(95)
        try:
            part1, nm = L[0:2], L[4:6]
            ifh, ivft, iv34 = ival(L[30:33]), ival(L[48:51]), ival(L[63:66])
            ir34 = [ival(L[72 + 6 * n:77 + 6 * n]) for n in range(4)]
        except ValueError:
            break
        if part1 == basin and nm == num:
            if ifh == itim:
                vmx06 = F(F(ivft) * F(0.514668039))
                if iv34 == 34:
                    for n in range(4):
                        r = F(F(ir34[n]) * F(vobs / vmx06))
                        if r > 0 and r34modm < r:
                            r34modm = r
                break
            vmx06 = F(-999.0)
    return vmx06, r34modm


@dataclass
class CombineResult:
    state: object                       # vi_io.ViData: storm_anl_combine, or storm_env_new (weak)
    weak: bool
    txt: tuple = None                   # storm_txt: vmax obs, vmax model, psfc obs, psfc model
    flag: tuple = None                  # flag_file: TWMAX, RWMAX1, fact, psfc_obs
    param: tuple = None                 # parameter: RMW2, ROC2_save


def first_max(val, mask, start=0.0):
    """first point (C order) where val is larger than all before it (from start) and mask holds."""
    w = np.where(mask, val, -np.inf)
    fl = int(np.argmax(w))
    if not (w.ravel()[fl] > start):
        return None
    return np.unravel_index(fl, val.shape)


def anl_combine(env, inp, pert, sym, vitline, trak_lines, basin="AL", igfs_flag=0, initopt=0, vi_cloud=0,
                domsize=45, itim=6):
    """Put the storm perturbation into the environment at the observed position; see the module doc."""
    MPI = par.MPI
    t_start = time.time()
    c = comm()
    nproc = c.Get_size()
    ivi_cloud, idomsize = int(vi_cloud), int(domsize)
    if igfs_flag not in (0, 6):
        raise ValueError(f"igfs_flag {igfs_flag}: only 0 and 6")
    irange, iwrange = (200 if idomsize < 20 else 300), 150
    eps4, eps6 = F(1.0e-4), F(1.0e-6)
    v34kt, v64kt = F(F(34.0) / F(1.944)), F(F(64.0) / F(1.944))
    deg2rad = F(PI / F(180.0))
    deg2km = F(deg2rad * F(6.371e3))
    n_smth = sym.n_smth

    # ---- TC vitals
    vt = read_vital(vitline)
    clat_nhc = float(F(F(vt["iclat"]) * F(0.1)))
    clon_nhc = float(F(F(vt["iclon"]) * F(0.1)))
    sn, ew, depth = vt["sn"], vt["ew"], vt["depth"]
    if sn == "S":
        clat_nhc = -clat_nhc
    if ew == "W":
        clon_nhc = -clon_nhc
    psfc_obs = F(F(vt["ipsfc"]) * F(100.0))
    prmax = F(vt["irmax"])
    vobs = F(vt["ivobs"])
    vobs_o = vobs
    vrmax = F(vt["ir_vobs"])
    vobs = max(vobs, F(1.0))
    vrmax = max(vrmax, F(19.0))
    if vt["ivobs"] >= 20 and n_smth != 0:
        n_smth = 1
    r34obs, r34obsm, acount = F(0.0), F(0.0), F(0.0)
    for x in vt["ir_v4"]:
        if x > 0:
            r34obs = F(r34obs + F(x))
            acount = F(acount + F(1.0))
            if r34obsm < F(x):
                r34obsm = F(x)
    if acount > F(0.5):
        r34obs = F(r34obs / acount)

    # ---- the environment: rows of this rank
    g = env.grid
    nx, ny, nz, i360 = g.nx, g.ny, g.nz, env.i360
    if i360 == 360 and clon_nhc < 0:
        clon_nhc += 360.0
    if -10.0 <= clon_nhc <= 10.0:
        clon_nhc -= 360.0
        i360 = 720
    kmx = 2 * nz + 1 if nz <= 60 else 121
    rows = env.rows
    j0, j1, nr = rows.j0, rows.j1, rows.nr
    lon1, lat1, lon2, lat2 = g.rot_lon1, g.rot_lat1, g.rot_lon2, g.rot_lat2
    central_lon, central_lat = g.cen_lon, g.cen_lat
    pmid1, t1, q1, u1, v1, dzdt = env["pfull"], env["t"], env["q"], env["u"], env["v"], env["w"]
    z1, p1 = env["z"], env["phalf"]
    hlon, hlat = g.lon, g.lat
    vlon, vlat = hlon, hlat
    eta1, eta2 = g.ak, g.bk
    cl_names = CLOUD_NAMES[:len(vio.cloud_names(ivi_cloud))]
    clouds = {nm: env[nm.lower()] for nm in cl_names}
    glon = hlon
    log(f"vi_combine: {nx}x{ny}x{nz}, KMX {kmx}, I360 {i360}, igfs_flag {igfs_flag}, initopt {initopt}, "
        f"vi_cloud {ivi_cloud}, {nproc} ranks; read {time.time() - t_start:.1f}s")

    # SLP, surface Z, T, q of the environment
    tv1 = F(t1[0] * F(F(1.0) + F(D608 * q1[0])))
    zmid = F(F(F(z1[0] + z1[1]) * F(0.5)) + F(F(F(F(0.5) * tv1) / GAMMA)
                                             * F(F(F(2.0) - pw(F(p1[0] / pmid1[0]), COEF3))
                                                 - pw(F(p1[1] / pmid1[0]), COEF3))))
    a = F(F(GAMMA * zmid) / tv1)
    slp1 = F(pmid1[0] * pw(F(F(1.0) + a), COEF2))
    zs1 = z1[0].copy()
    ts1 = F(t1[0] + F(F(GAMMA * F(z1[1] - z1[0])) * F(0.5)))
    qs1 = q1[0].copy()

    # ---- vi_inp: C101; the HAFS clouds when cycled
    c101 = inp.full("f10m")

    # ---- rotated grid of the domain (EARTH_LATLON_AGRID) on demand
    dlmd = F(F(lon2 - lon1) / F(nx - 1))
    dphd = F(F(lat2 - lat1) / F(ny - 1))

    def hlon3_at(jj, ii):
        """HLON3, HLAT3 at 0-based indices (VLON3 = HLON3)."""
        rot_lon = F(lon1 + F(dlmd * F(ii)))
        rot_lat = F(lat1 + F(dphd * F(jj)))
        glo, gla = rtll(rot_lon.astype(f8), rot_lat.astype(f8), f8(central_lon), f8(central_lat))
        glo, gla = F(glo), F(gla)
        if i360 == 360:
            glo = np.where(glo < 0, F(glo + F(360.0)), glo)
        elif i360 == 180:
            glo = np.where(glo > 0, F(glo - F(360.0)), glo)
        elif i360 == 720:
            glo = F(glo - F(360.0))
        return glo, gla

    # ---- the storm perturbation (anl_pert's storm_pert_new)
    hlat2, hlon2 = hlat, hlon
    vlat2, vlon2 = hlat2, hlon2
    pcst = pert.pcst
    st_name = pert.name
    clon_new, clat_new = pert.clon_new, pert.clat_new
    if i360 == 360 and clon_new < 0:
        clon_new += 360.0
    iwmin1, iwmax1, jwmin1, jwmax1 = (x + 1 for x in pert.box)
    pbox = (jwmax1 - jwmin1 + 1, iwmax1 - iwmin1 + 1)
    pj0, pi0 = jwmin1 - 1, iwmin1 - 1

    def full2d(b):
        a_ = np.zeros((ny, nx), F)
        a_[pj0:pj0 + pbox[0], pi0:pi0 + pbox[1]] = b
        return a_
    slp_1 = full2d(pert.slp)
    u_850 = full2d(pert.u[0])                         # K850 = 1
    v_850 = full2d(pert.v[0])

    def pert_window(a3, r0, r1, c0, c1, scale=None):
        """(kmx, r1-r0, c1-c0) of a box perturbation a3 (kmx, by, bx) (zero outside the box)."""
        out_ = np.zeros((a3.shape[0], r1 - r0, c1 - c0), F)
        a0, a1 = max(r0, pj0), min(r1, pj0 + pbox[0])
        b0, b1 = max(c0, pi0), min(c1, pi0 + pbox[1])
        if a0 < a1 and b0 < b1:
            out_[:, a0 - r0:a1 - r0, b0 - c0:b1 - c0] = a3[:, a0 - pj0:a1 - pj0, b0 - pi0:b1 - pi0]
        if scale is not None:
            out_ = F(out_ * scale)
        return out_

    # ---- anl_pert's storm size, model track
    aaa1, bbb1 = sym.aaa, sym.bbb
    prmax, rad_1 = sym.prmax, sym.rad_1
    basin = {"L": "AL", "W": "WP", "E": "EP", "C": "CP"}.get(st_name[2:3], basin)
    vmx06, r34modm = read_trak_r34(trak_lines, basin, st_name[:2], itim, vobs)

    # ---- symmetric 1st-level vortex wind, RMW and R34 of the model vortex
    u_s, v_s, twmax, rwmax = split_sym_asy(u_850, v_850, vlon2, vlat2, clon_new, clat_new)
    cost = F(math.cos(clat_new * float(PI180)))
    rmx_d = max(F(F(2.5) * rwmax), F(2.0))
    d_max = F(4.5) if (vobs > F(30.0) and clat_nhc > 30.0) else F(3.5)
    rmx_d = min(rmx_d, d_max)
    r05 = sq8((vlat2.astype(f8) - clat_new) ** 2 + ((vlon2.astype(f8) - clon_new) * f8(cost)) ** 2)
    vm2 = F(F(u_850 * u_850) + F(v_850 * v_850))
    pos = first_max(vm2, r05 < rmx_d)
    if pos is None:
        raise RuntimeError("no 1st-level vortex wind within RMX_d")
    jmax1, imax1 = pos
    r_max_w, vvmax = r05[pos], F(np.sqrt(vm2[pos]))
    vs2 = F(F(u_s * u_s) + F(v_s * v_s))
    vsmax = F(np.sqrt(np.max(np.where(r05 < rmx_d, vs2, F(0.0)))))
    v34sym = F(F(v34kt * vsmax) / vobs)
    rmx_e = max(F(F(F(2.0) * r34obs) / deg2km), F(6.0))
    sel = (vs2 >= F(v34sym * v34sym)) & (r05 < rmx_e) & (r05 > 0)
    r34deg = F(r05[sel].max()) if sel.any() else F(0.0)
    r34deg = F(F(r34deg * vvmax) / vsmax)
    r34mod = F(r34deg * deg2km)
    rmax_01 = F(F(max(rwmax, r_max_w) * F(111.12)) * cost)
    log(f"  model vortex: TWMAX {float(twmax):.4f} RWMAX {float(rwmax):.2f} vvmax {float(vvmax):.3f} "
        f"vsmax {float(vsmax):.3f} R34mod {float(r34mod):.2f} R34modm(trak) {float(r34modm):.2f}")

    # ---- storm size: target RMW / ROCI or R34 (iparam 2)
    if F(5.0) < r34modm < rmax_01:
        r34modm = F(rmax_01 + F(5.0))
    r34obs, r34mod = r34obsm, r34modm
    if r34modm > F(5.0) and r34obsm > F(5.0):
        rt_max = F(max(rmax_01, vrmax) + F(150.0))
        dr_vd, dr_vb = F(r34modm - rt_max), F(r34obsm - rt_max)
        if min(dr_vd, dr_vb) < 0:
            if dr_vd > dr_vb:
                r34modm = F(F(r34modm + rt_max) - r34obs)
                r34obsm = rt_max
            else:
                r34obsm = F(F(r34obsm + rt_max) - r34mod)
                r34modm = rt_max
    tsth = True
    rvmax5 = F(vrmax + F(5.0))
    if r34modm > F(5.0) and r34obsm > F(5.0):
        if vobs > v64kt and vvmax > v64kt:
            tsth = False
        elif vobs > F(22.0) and vrmax < F(50.0) and r34modm > rmax_01 and r34obsm > rvmax5:
            if r34modm < vrmax:
                add = max(F(2.0), F(F(vrmax - r34modm) + F(2.0)))
                r34obs, r34mod = F(add + r34obsm), F(add + r34modm)
            else:
                r34obs, r34mod = F(r34obsm + F(2.0)), F(r34modm + F(2.0))
            tsth = False
    rmax_0 = F(F(max(rwmax, r_max_w) * F(111.12)) * cost)
    fact = F(F(F(0.5) * F(vrmax + rmax_0)) / rmax_0)
    ftmin = F(F(0.95) - F(F(rmax_0 - F(20.0)) * F(0.005)))
    if rmax_0 >= F(30.0):
        ftmin = F(0.90)
    elif rmax_0 <= F(20.0):
        ftmin = F(0.95)
    if rmax_0 < F(19.0) and vrmax < F(19.0):
        ftmin = F(1.0)
    if ftmin < F(0.9):
        ftmin = F(0.9)
    ftmax = F(1.15)
    if depth in ("S", "M"):
        ftmin, ftmax = F(0.85), F(1.15)
        if rmax_0 <= F(50.0):
            ftmin = F(0.9)
        if rmax_0 <= F(40.0):
            ftmin = F(0.95)
    if initopt > 0:
        fact, ftmin, ftmax = F(1.0), F(1.0), F(1.0)
    fact = min(max(fact, ftmin), ftmax)
    rmw1 = max(F(rmax_0 / deg2km), F(0.01))
    rmw2 = F(F(F(0.5) * F(rmax_0 + vrmax)) / deg2km)
    rmw2 = max(F(ftmin * rmw1), min(rmw2, F(ftmax * rmw1)))
    roc1_save = max(F(rad_1 / deg2km), F(rmw1 + F(0.01)))
    roc2_save = max(F(prmax / deg2km), F(rmw2 + F(0.01)))
    if vrmax < F(50.0):
        roc1_save = roc2_save
    else:
        roc2_save = max(F(F(0.85) * roc1_save), min(roc2_save, F(F(1.15) * roc1_save)))
    if tsth:
        roc1 = max(F(rad_1 / deg2km), F(rmw1 + F(0.01)))
        roc2 = max(F(prmax / deg2km), F(rmw2 + F(0.01)))
        if vrmax < F(50.0):
            roc1 = roc2
        else:
            roc2 = max(F(F(0.85) * roc1), min(roc2, F(F(1.15) * roc1)))
    else:
        roc1 = max(F(r34mod / deg2km), F(rmw1 + F(0.01)))
        roc2 = max(F(r34obs / deg2km), F(rmw2 + F(0.01)))
        roc2 = max(F(F(0.85) * roc1), min(roc2, F(F(1.15) * roc1)))
    if initopt > 0:
        rmw2, roc2 = rmw1, roc1
    ddd = F(F(1.0) / F(F(roc1 * rmw1) * F(roc1 - rmw1)))

    def aaa_of(rmw2_, roc2_):
        return F(F(F(rmw2_ * F(roc1 * roc1)) - F(F(rmw1 * rmw1) * roc2_)) * ddd)

    def bbb_of(rmw2_, roc2_):
        return F(F(F(2.0) * F(F(roc2_ * rmw1) - F(roc1 * rmw2_))) * ddd)

    def roc2_of(bbb_, rmw2_):
        return F(F(F(F(F(0.5) * bbb_) * roc1) * F(roc1 - rmw1)) + F(F(roc1 * rmw2_) / rmw1))
    aaa, bbb = aaa_of(rmw2, roc2), bbb_of(rmw2, roc2)
    bbb_t1, bbb_t2 = F(0.1), F(-0.1)
    if bbb > bbb_t1:
        if vobs > v64kt and vvmax > v64kt:
            bbb = bbb_t1
            roc2 = roc2_of(bbb, rmw2)
            aaa = aaa_of(rmw2, roc2)
        elif vrmax < F(50.0) and depth != "D":
            if rmw2 < rmw1:
                rmw2 = min(F(F(1.1) * rmw2), rmw1)
            aaa, bbb = aaa_of(rmw2, roc2), bbb_of(rmw2, roc2)
            if bbb > bbb_t1:
                bbb = bbb_t1
                if rmw2 < rmw1:
                    rmw2 = min(F(F(1.1) * rmw2), rmw1)
                roc2 = roc2_of(bbb, rmw2)
                aaa = aaa_of(rmw2, roc2)
        else:
            bbb = bbb_t1
            roc2 = roc2_of(bbb, rmw2)
            aaa = aaa_of(rmw2, roc2)
    if bbb < bbb_t2:
        bbb = bbb_t2
        roc2 = roc2_of(bbb, rmw2)
        aaa = aaa_of(rmw2, roc2)
    if aaa < 0:
        raise RuntimeError(f"anl_combine: aaa = {float(aaa)} < 0")
    aaa = max(F(0.85), min(aaa, F(1.15)))
    if initopt == 0:
        aaa, bbb = aaa1, bbb1
    log(f"  size: fact {float(fact):.4f} rmw1 {float(rmw1):.4f} rmw2 {float(rmw2):.4f} roc2_save "
        f"{float(roc2_save):.4f} aaa {float(aaa):.6f} bbb {float(bbb):.6f} TSTH {tsth}")

    # ---- storm box at the observed position
    distt = F((hlon2.astype(f8) - clon_new) ** 2 + (hlat2.astype(f8) - clat_new) ** 2)
    jcst, icst = (int(x) + 1 for x in np.unravel_index(int(np.argmin(distt)), distt.shape))
    id_indx = max(icst - iwmin1, iwmax1 - icst)
    jd_indx = max(jcst - jwmin1, jwmax1 - jcst)
    iwmin1, iwmax1 = max(icst - id_indx, 1) - 8, min(icst + id_indx, nx) + 8
    jwmin1, jwmax1 = max(jcst - jd_indx, 1) - 8, min(jcst + jd_indx, ny) + 8
    distt = F(((hlon.astype(f8) - clon_nhc) * f8(cost)) ** 2 + (hlat.astype(f8) - clat_nhc) ** 2)
    jctr, ictr = (int(x) + 1 for x in np.unravel_index(int(np.argmin(distt)), distt.shape))
    del distt
    slp1_full = rows.gather2d(slp1)
    pt_c = F(0.0)
    for jj in range(jctr - 2, jctr + 3):
        for ii in range(ictr - 2, ictr + 3):
            pt_c = F(pt_c + F(slp1_full[jj - 1, ii - 1] * F(1.0)))
    psfc_env = F(pt_c / F(F(25.0) + F(1.0e-20)))
    psfc_obs1 = min(F(-0.01), F(psfc_obs - psfc_env))
    usc_1, vsc_1 = u_850, v_850                       # U_1(:,:,1) (vobs >= 5) = U_850 (K850 = 1)
    knhc, mnhc = 1 + (nx - 1) // 2, 1 + (ny - 1) // 2
    ddx = F(glon[mnhc - 1, knhc] - glon[mnhc - 1, knhc - 1])
    ddy = F(hlat[mnhc, knhc - 1] - hlat[mnhc - 1, knhc - 1])
    ddx = F(0.02) if ddx == 0 else ddx
    ddy = F(0.02) if ddy == 0 else ddy
    mdx = int((clon_nhc - clon_new) / float(ddx))
    mdy = int((clat_nhc - clat_new) / float(ddy))
    nxt, nyt = iwmax1 - iwmin1 + 1, jwmax1 - jwmin1 + 1
    jt, it_ = np.meshgrid(np.arange(nyt), np.arange(nxt), indexing="ij")
    tj = jt + jwmin1 - 1 + mdy                        # 0-based target (= source of HLON3) indices
    ti = it_ + iwmin1 - 1 + mdx
    if tj.min() < 0 or ti.min() < 0 or tj.max() >= ny or ti.max() >= nx:
        raise RuntimeError(f"storm box (i {ti.min() + 1}:{ti.max() + 1}, j {tj.min() + 1}:{tj.max() + 1}) "
                           f"outside the {nx}x{ny} domain")
    log(f"  centres: pert (icst,jcst) ({icst},{jcst}), obs (ictr,jctr) ({ictr},{jctr}), shift MDX {mdx} MDY {mdy}, "
        f"box {nxt}x{nyt}; psfc_env {float(psfc_env):.1f}")
    # inverse stretch of the target positions (iparam 2), interpolation from the perturbation grid
    h3lon, h3lat = hlon3_at(tj, ti)
    xxx = F(h3lon.astype(f8) - clon_new)
    yyy = F(h3lat.astype(f8) - clat_new)
    if abs(bbb) < eps4:
        h1lon = F((h3lon.astype(f8) - clon_new) / f8(aaa) + clon_new)
        h1lat = F((h3lat.astype(f8) - clat_new) / f8(aaa) + clat_new)
    else:
        zzz = F(np.sqrt(F(F(xxx * xxx) + F(yyy * yyy))))
        dd = F(F(aaa * aaa) + F(F(F(2.0) * bbb) * zzz))
        with np.errstate(divide="ignore", invalid="ignore"):
            rrr = F(F(np.sqrt(np.maximum(dd, F(0.0))) - aaa) / bbb)
            h1lon = np.where(dd < 0, F(f8(F(xxx / aaa)) + clon_new), F(F(F(rrr * xxx) / zzz).astype(f8) + clon_new))
            h1lat = np.where(dd < 0, F(f8(F(yyy / aaa)) + clat_new), F(F(F(rrr * yyy) / zzz).astype(f8) + clat_new))
        h1lon = np.where(zzz < eps6, F(clon_new), h1lon)
        h1lat = np.where(zzz < eps6, F(clat_new), h1lat)
    h1lat = F((h1lat.astype(f8) + clat_new) - clat_nhc)
    h1lon = F((h1lon.astype(f8) + clon_new) - clon_nhc)
    clat_new, clon_new = clat_nhc, clon_nhc
    iih, jjh, hbw = g2t2h(h1lat, h1lon, dlmd, dphd, lon1, lat1, central_lat, central_lon)
    del h3lon, h3lat, h1lon, h1lat, xxx, yyy
    valid = (iih[..., 0] >= 1) & (iih[..., 0] <= nx - 1) & (jjh[..., 0] >= 1) & (jjh[..., 0] <= ny - 1)
    vti, vtj = ti[valid], tj[valid]                   # valid targets (C order of the box)
    vii, vjj, vw = iih[valid] - 1, jjh[valid] - 1, hbw[valid]
    del iih, jjh, hbw

    # first-level wind of the moved vortex and the environment, max 10-m wind
    usc1 = np.zeros((ny, nx), F)
    vsc1 = np.zeros((ny, nx), F)
    usc1[vtj, vti] = wsum4(vw, usc_1[vjj, vii])
    vsc1[vtj, vti] = wsum4(vw, vsc_1[vjj, vii])
    uscm = rows.gather2d(u1[0])
    vscm = rows.gather2d(v1[0])
    rbox = sq8((vlat[tj, ti].astype(f8) - clat_new) ** 2 + ((vlon[tj, ti].astype(f8) - clon_new) * f8(cost)) ** 2)
    rmx_d = max(F(F(F(2.0) * rwmax) * fact), F(3.0))
    rmx_d = min(rmx_d, F(3.5))
    smax2 = F(F(np.sqrt(F(sqr(F(usc1[tj, ti] + uscm[tj, ti])) + sqr(F(vsc1[tj, ti] + vscm[tj, ti])))))
              * c101[tj, ti])
    pos = first_max(smax2, rbox < rmx_d)
    if pos is None:
        raise RuntimeError("no surface wind within RMX_d of the new centre")
    j_max, i_max = int(tj[pos]), int(ti[pos])
    vs_t = vmax_s = smax2[pos]
    usc2 = F(usc1 + uscm)
    vsc2 = F(vsc1 + vscm)
    rwmax1 = F(float(F(F(rwmax * fact) * F(111.12))) * math.cos(clat_new * float(PI180)))
    log(f"  vs_t {float(vs_t):.3f} (obs {float(vobs):.1f}) at i {i_max + 1} j {j_max + 1}; RWMAX1 {float(rwmax1):.3f}")

    # ---- clouds and W on the pressure levels, relocated to the observed centre
    cr = None
    if ivi_cloud >= 1:
        t0 = time.time()
        cr = CloudRelocation(rows, nx, ny, ictr, jctr, icst, jcst, irange, iwrange, pcst)
        pnames = ["QC", "QR", "QS", "QG", "QI", "DZDT"] + (["NCI", "NCR"] if ivi_cloud == 2 else [])
        src = {nm: (dzdt if nm == "DZDT" else clouds[nm]) for nm in pnames}
        if igfs_flag == 6:
            vname = {"DZDT": "w", **{nm: nm.lower() for nm in CLOUD_NAMES}}
            sl = slice(cr.g0 - j0, cr.g1 - j0)
            src2 = {nm: inp[vname[nm]][:, sl] for nm in pnames}
            cr.to_pcst(src, pmid1, src2, inp["pfull"][:, sl])
            del src2
        else:
            cr.to_pcst(src, pmid1)
        cr.relocate(n_smth, hafs=igfs_flag == 6)
        log(f"  clouds on PCST and relocation ({cr.nslabs} level slabs): {time.time() - t0:.1f}s")

    def put_clouds(pm_new):
        if cr is not None:
            cr.put(pm_new, {nm: (dzdt if nm == "DZDT" else clouds[nm]) for nm in cr.p})

    # ---- my targets and the source window of their interpolation
    mine = (vtj >= j0) & (vtj < j1)
    mti, mtj = vti[mine], vtj[mine] - j0
    mii, mjj, mw = vii[mine], vjj[mine], vw[mine]
    nt = mti.size
    if nt:
        sr0, sr1, sc0, sc1 = int(mjj.min()), int(mjj.max()) + 1, int(mii.min()), int(mii.max()) + 1
    else:
        sr0 = sr1 = sc0 = sc1 = 0
    wjj, wii = mjj - sr0, mii - sc0

    def corners(a3):
        """(kmx, nt, 4) values of a window field at the corners of my targets."""
        return a3[:, wjj, wii]

    def interp_box(a3):
        """WRK (REAL(8), kmx x nt) of a window field."""
        return f8(wsum4(mw[None], corners(a3)))

    t_1 = pert_window(pert.t, sr0, sr1, sc0, sc1)
    q_1 = pert_window(pert.q, sr0, sr1, sc0, sc1)
    tenv = rows.window(pert.t_env, sr0, sr1, sc0, sc1)
    hw_lon, hw_lat = hlon[sr0:sr1, sc0:sc1], hlat[sr0:sr1, sc0:sc1]

    def esrr(tek2, tek1):
        return ex(F(F(F(4302.645) * F(tek2 - tek1)) / F(F(tek2 - F(29.66)) * F(tek1 - F(29.66)))))

    weak = vs_t < vobs and initopt == 0
    if weak:
        # ===== IFLAG = 1: vortex too weak -> storm_env_new for anl_enhance
        flag, param = (twmax, rwmax1, fact, psfc_obs), (rmw2, roc2_save)
        beta = F(1.0)
        cm = CortMat(sym, nz, beta, aaa, bbb, sn, clat_new)
        slp_1 = F(F(slp_1 * beta) + cm.apply(cm.weights(hlon, hlat), cm.rpb))
        pct_m = min(F(0.0), F(slp_1.min()))
        ps_rat2 = F(psfc_obs1 / F(pct_m - F(100.0)))
        t_x = cm.apply(cm.weights(hw_lon, hw_lat), cm.ctmp)
        tek1 = F(tenv + t_1)
        if ps_rat2 < F(1.0):
            slp_1 = F(slp_1 * ps_rat2)
            t_1 = F(F(F(t_1 * beta) + t_x) * ps_rat2)
        else:
            t_1 = F(F(t_1 * beta) + t_x)
        q_1 = F(esrr(F(tenv + t_1), tek1) * q_1)
        del t_x, tek1
        log(f"  IFLAG 1: pct_m {float(pct_m):.2f} ps_rat2 {float(ps_rat2):.5f}")
        if nt:
            slp1[mtj, mti] = F(F(F(F(slp1[mtj, mti] + F(mw[:, 0] * slp_1[mjj[:, 0], mii[:, 0]]))
                                   + F(mw[:, 1] * slp_1[mjj[:, 1], mii[:, 1]]))
                                 + F(mw[:, 2] * slp_1[mjj[:, 2], mii[:, 2]])) + F(mw[:, 3] * slp_1[mjj[:, 3], mii[:, 3]]))
            pwt = PcstWeights(pmid1[:, mtj, mti], pcst)
            t1[:, mtj, mti] = pwt.add(t1[:, mtj, mti], interp_box(t_1))
            q1[:, mtj, mti] = pwt.add(q1[:, mtj, mti], interp_box(q_1))
        del t_1, q_1
        pmid1, p1, pd1, z1 = recompute_p_z(slp1, zs1, ts1, qs1, t1, q1, eta1, eta2)
        pmv1 = pmid1
        u_1 = pert_window(pert.u, sr0, sr1, sc0, sc1)
        v_1 = pert_window(pert.v, sr0, sr1, sc0, sc1)
        if nt:
            pwv = PcstWeights(pmv1[:, mtj, mti], pcst)
            u1[:, mtj, mti] = pwv.add(u1[:, mtj, mti], interp_box(u_1))
            v1[:, mtj, mti] = pwv.add(v1[:, mtj, mti], interp_box(v_1))
        del u_1, v_1
        u1[0] = usc2[j0:j1]
        v1[0] = vsc2[j0:j1]
        put_clouds(pmid1)
        weak, txt = True, None
    else:
        # ===== the combined vortex is strong enough: storm_anl_combine
        log("  recycled vortex will NOT be enhanced by the bogus vortex")
        beta = F(1.0)
        vobs = F(vobs_o / F(c101[j_max, i_max] + F(1.0e-10)))
        uu11, vv11 = F(beta * usc1[j_max, i_max]), F(beta * vsc1[j_max, i_max])
        uum1, vvm1 = uscm[j_max, i_max], vscm[j_max, i_max]
        qq = F(np.sqrt(max(F(F(F(F(uu11 * uu11) + F(vv11 * vv11)) * F(vobs * vobs))
                             - sqr(F(F(vv11 * uum1) - F(uu11 * vvm1)))), F(1.0e-20))))
        beta1 = F(F(F(-F(F(uum1 * uu11) + F(vvm1 * vv11))) + qq) / F(F(F(uu11 * uu11) + F(vv11 * vv11)) + F(1.0e-20)))
        if beta1 > F(1.0) or beta1 < F(0.0):
            beta1 = F(1.0)
        beta = F(beta * beta1)
        beta = max(beta, F(F(10.0) / vmax_s))
        beta = min(beta, F(1.0))
        if initopt > 0:
            beta = F(1.0)
        t_4, q_4 = t_1, q_1
        usc2 = F(F(beta * usc1) + uscm)
        vsc2 = F(F(beta * vsc1) + vscm)
        cm = CortMat(sym, nz, beta, aaa, bbb, sn, clat_new)
        if initopt > 0:
            slp_x = np.zeros((ny, nx), F)
            t_x = np.zeros_like(t_1)
        else:
            slp_x = cm.apply(cm.weights(hlon, hlat), cm.rpb)
            t_x = cm.apply(cm.weights(hw_lon, hw_lat), cm.ctmp)
        slp_1 = F(F(slp_1 * beta) + slp_x)
        pct_m = F(min(F(0.0), F(slp_1.min())) + F(50.0))
        ps_rat = F(psfc_obs1 / F(pct_m - F(1.0e-20)))
        ps_rat = min(max(ps_rat, F(-10.0)), F(10.0))
        if initopt > 0:
            ps_rat = F(1.0)
        slp_1 = F(slp_1 * ps_rat)
        tek1 = F(tenv + t_1)
        t_1 = F(F(F(t_1 * beta) + t_x) * ps_rat)
        q_1 = F(esrr(F(tenv + t_1), tek1) * q_1)
        del t_x, tek1
        log(f"  beta {float(beta):.4f} ps_rat {float(ps_rat):.5f} vobs(10m) {float(vobs):.3f}")
        if nt:
            # surface: SLP, TS1 and QS1 (RH kept) at the surface pressure P1(1)
            ps = p1[0, mtj, mti]
            kmx_ = len(pcst)
            k1 = np.searchsorted(-pcst, -ps, side="left")          # first K1 >= 2 with PCST(K1) <= ps, 0-based
            k1 = np.clip(k1, 1, kmx_ - 1)
            fact1 = F(F(ps - pcst[k1]) / F(pcst[k1 - 1] - pcst[k1]))
            lo_, hi_ = ps >= pcst[0], ps <= pcst[kmx_ - 1]

            def surf(a3):
                cv = corners(a3)                                   # (kmx, nt, 4)
                v_ = F(F(cv[k1, np.arange(nt)] * F(F(1.0) - fact1)[:, None])
                       + F(cv[k1 - 1, np.arange(nt)] * fact1[:, None]))
                return np.where(lo_[:, None], cv[0], np.where(hi_[:, None], cv[kmx_ - 1], v_)).astype(F)
            u21, v21, t21 = surf(t_4), surf(q_4), surf(t_1)
            sl = slp_1[mjj, mii]
            slp1[mtj, mti] = F(F(F(F(slp1[mtj, mti] + F(mw[:, 0] * sl[:, 0])) + F(mw[:, 1] * sl[:, 1]))
                                 + F(mw[:, 2] * sl[:, 2])) + F(mw[:, 3] * sl[:, 3]))

            def acc(base, v_):
                return F(F(F(F(base + F(mw[:, 0] * v_[:, 0])) + F(mw[:, 1] * v_[:, 1])) + F(mw[:, 2] * v_[:, 2]))
                         + F(mw[:, 3] * v_[:, 3]))
            tenv1 = ts1[mtj, mti]
            ts_new = acc(tenv1, t21)
            t_old = acc(tenv1, u21)
            q_old = acc(qs1[mtj, mti], v21)
            ts1[mtj, mti] = ts_new
            qs1[mtj, mti] = F(q_old + F(F(esrr(ts_new, t_old) - F(1.0)) * q_old))
        pmid1, p1, pd1, z1 = recompute_p_z(slp1, zs1, ts1, qs1, t1, q1, eta1, eta2)
        pmv1 = pmid1
        if nt:
            pwt = PcstWeights(pmid1[:, mtj, mti], pcst)
            tenv1, qenv1 = t1[:, mtj, mti], q1[:, mtj, mti]
            tn = pwt.add(tenv1, interp_box(t_1))
            q_old = pwt.add(qenv1, interp_box(q_4))
            t_old = pwt.add(tenv1, interp_box(t_4))
            t1[:, mtj, mti] = tn
            q1[:, mtj, mti] = F(q_old + F(F(esrr(tn, t_old) - F(1.0)) * q_old))
        del t_1, q_1, t_4, q_4
        pmid1, p1, pd1, z1 = recompute_p_z(slp1, zs1, ts1, qs1, t1, q1, eta1, eta2)
        u_1 = pert_window(pert.u, sr0, sr1, sc0, sc1, beta)
        v_1 = pert_window(pert.v, sr0, sr1, sc0, sc1, beta)
        if nt:
            pwv = PcstWeights(pmv1[:, mtj, mti], pcst)
            u1[:, mtj, mti] = pwv.add(u1[:, mtj, mti], interp_box(u_1))
            v1[:, mtj, mti] = pwv.add(v1[:, mtj, mti], interp_box(v_1))
        del u_1, v_1
        u1[0] = usc2[j0:j1]
        v1[0] = vsc2[j0:j1]
        put_clouds(pmid1)
        press1 = F(c.allreduce(float(slp1.min()) if nr else 1.0e20, op=MPI.MIN))
        txt, flag, param = (vobs, vs_t, psfc_obs, press1), None, None
        log(f"  final: vmax_obs {float(vobs):.3f} vmax_mod {float(vs_t):.3f} psfc_obs {float(psfc_obs):.1f} "
            f"psfc_mod {float(press1):.1f}")
        weak = False

    # ---- the result (storm_env_new or storm_anl_combine)
    grid = env.grid
    if i360 == 720:
        central_lon = F(central_lon + F(360.0))
        grid = replace(grid, cen_lon=central_lon, lon=F(hlon + F(360.0)))
        i360 = 180 if central_lon < 0 else 360
    fields = dict(pfull=pmid1, t=t1, q=q1, u=u1, v=v1, w=dzdt, z=z1, phalf=p1)
    fields.update({nm.lower(): clouds[nm] for nm in cl_names})
    state = vio.ViData(grid, rows, fields=fields, i360=i360)
    log(f"--- vi_combine ({'storm_env_new' if weak else 'storm_anl_combine'}) completed in "
        f"{time.time() - t_start:.1f}s ---")
    return CombineResult(state, weak, txt, flag, param)
