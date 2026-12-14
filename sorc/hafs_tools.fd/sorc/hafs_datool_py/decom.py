"""Fourier wave-number decomposition of a field around the centre of a square window (decom,
scinex, transf, transf0, transf000, transi in sub_decom.f90).

authors and history:
     -- 202410, JungHoon Shin created the f77 subroutines (sub_decom.f90)
     -- 202411, Yonghui Weng changed the format to f90
     -- 202611, Python version created by Yonghui Weng

decom is linear in the field, so Decom builds it once per window size and wave number:
  1. the nx x nx window is refined to (2nx-1)^2 points (midpoints are averages) and the 8
     points around the centre are relaxed towards the next ring;
  2. sampled on lm radii (0, 1, 2, ... half grid lengths) x 360 azimuths with the 16-point
     Bessel interpolation of scinex (bilinear near the edge, linear extrapolation outside);
  3. smoothed over 6 azimuths (-2..+3 degrees);
  4. wave number 0 (the azimuthal mean, smoothed 1-2-1 in radius) and/or wave numbers 1..mc of
     the asymmetric part (mc >= 0: sum of 0..mc; mc < 0: only |mc|);
  5. back to the Cartesian points with transi's second-order Taylor expansion.
Arrays keep the Fortran index order: f[i, j] is Fortran f(i+1, j+1).

transi takes the cylindrical point nearest to each Cartesian point, (lm, ln) = (nint(r)+1,
nint(phi)+1), but its Taylor offsets are dr = r - lm and da = phi - ln*dd: one radius step and
one azimuth step too far, so it reconstructs the value at (r - 1 half grid length, phi - 1 deg).
centered=False keeps that (as the Fortran); centered=True uses dr = r - (lm-1),
da = phi - (ln-1)*dd.
"""

import numpy as np

LN = 360                    # azimuths (ln in decom)
DD = 360.0 / LN             # azimuth step, deg


def _scinex_weights(gm, gn, lq, lp):
    """scinex at the points (gm, gn) (1-based, gm along the first index) of a (lq, lp) field as
    (idx, w): value = sum(w * field.ravel()[idx], axis=1), 16 terms per point."""
    gm = np.asarray(gm, np.float64).ravel()
    gn = np.asarray(gn, np.float64).ravel()
    npt = gm.size
    idx = np.zeros((npt, 16), np.int64)
    w = np.zeros((npt, 16))
    nterm = np.zeros(npt, np.int64)
    igm, jgn = np.trunc(gm).astype(np.int64), np.trunc(gn).astype(np.int64)    # Fortran int()
    fm, fn = gm - igm, gn - jgn
    fm[fm < 1e-6] = 0.0
    fn[fn < 1e-6] = 0.0
    M, N, ms, ns, mr, nr = lq, lp, lq - 1, lp - 1, 2, 2

    def add(m, a, b, wt):
        """term wt * S(a, b) for the points m (a, b 1-based, scalars or arrays over all points)."""
        p = np.flatnonzero(m)
        if p.size == 0:
            return
        aa = np.broadcast_to(a, (npt,))[p]
        bb = np.broadcast_to(b, (npt,))[p]
        k = nterm[p]
        idx[p, k] = (aa - 1) * lp + (bb - 1)
        w[p, k] = np.broadcast_to(wt, (npt,))[p]
        nterm[p] += 1

    gA, gB = gm >= M, gm < 1
    gC = ~gA & ~gB
    nHi, nLo = gn >= N, gn < 1
    nMid = ~nHi & ~nLo
    one = np.ones(npt)

    # gm >= mmax
    m = gA & nHi
    e1, e2 = gm - M, gn - N
    add(m, M, N, 1 + e1 + e2); add(m, ms, N, -e1); add(m, M, ns, -e2)
    m = gA & nLo
    e1, e2 = gm - M, 1 - gn
    add(m, M, 1, 1 + e1 + e2); add(m, ms, 1, -e1); add(m, M, nr, -e2)
    m = gA & nMid                   # p + e*(p-h), p on row mmax, h on row ms
    e = gm - M
    add(m, M, jgn, (1 + e) * (1 - fn)); add(m, M, jgn + 1, (1 + e) * fn)
    add(m, ms, jgn, -e * (1 - fn)); add(m, ms, jgn + 1, -e * fn)
    # gm < mmin
    m = gB & nHi
    e2, e1 = gn - N, 1 - gm
    add(m, 1, N, 1 + e1 + e2); add(m, 1, ns, -e2); add(m, mr, N, -e1)
    m = gB & nLo
    e2, e1 = 1 - gn, 1 - gm
    add(m, 1, 1, 1 + e1 + e2); add(m, 1, nr, -e2); add(m, mr, 1, -e1)
    m = gB & nMid
    e = 1 - gm
    add(m, 1, jgn, (1 + e) * (1 - fn)); add(m, 1, jgn + 1, (1 + e) * fn)
    add(m, mr, jgn, -e * (1 - fn)); add(m, mr, jgn + 1, -e * fn)
    # mmin <= gm < mmax
    m = gC & nLo                    # p on column nmin, h on column nr
    e = 1 - gn
    add(m, igm, 1, (1 + e) * (1 - fm)); add(m, igm + 1, 1, (1 + e) * fm)
    add(m, igm, nr, -e * (1 - fm)); add(m, igm + 1, nr, -e * fm)
    m = gC & nHi
    e = gn - N
    add(m, igm, N, (1 + e) * (1 - fm)); add(m, igm + 1, N, (1 + e) * fm)
    add(m, igm, ns, -e * (1 - fm)); add(m, igm + 1, ns, -e * fm)
    bessel = gC & nMid & (gm < ms) & (gm >= mr) & (gn < ns) & (gn >= nr)
    m = gC & nMid & ~bessel         # bilinear
    add(m, igm, jgn, (1 - fm) * (1 - fn)); add(m, igm, jgn + 1, (1 - fm) * fn)
    add(m, igm + 1, jgn, fm * (1 - fn)); add(m, igm + 1, jgn + 1, fm * fn)
    fq, gq = 0.25 * (fm * fm - fm), 0.25 * (fn * fn - fn)
    wx = (fq, 1 - fm - fq, fm - fq, fq)          # igm-1 .. igm+2
    wy = (gq, 1 - fn - gq, fn - gq, gq)          # jgn-1 .. jgn+2
    for a in range(4):
        for b in range(4):
            add(bessel, igm - 1 + a, jgn - 1 + b, wx[a] * wy[b] * one)
    return idx, w


def _transi_weights(im, mm, centered):
    """transi from the (im, LN) cylindrical field to the odd points (1, 3, 5, ...) of the
    (2mm-1)^2 Cartesian field, i.e. the mm x mm window points, as (idx, w) with 9 terms."""
    mm2 = 2 * mm - 1
    m0 = n0 = (mm2 + 1) // 2
    jj, ii = np.meshgrid(np.arange(1, mm2 + 1, 2), np.arange(1, mm2 + 1, 2), indexing="ij")
    x = (jj - m0).astype(np.float64).ravel()
    y = (ii - n0).astype(np.float64).ravel()
    npt = x.size
    centre = (x == 0) & (y == 0)
    r1 = np.sqrt(x ** 2 + y ** 2)
    rs = np.where(centre, 1.0, r1)
    phi = np.arcsin(np.clip(x / rs, -1.0, 1.0))
    # the quadrant fixes of transi, applied one after the other as in the Fortran
    phi = np.where((x <= 0) & (y >= 0), -phi, phi)
    phi = np.where((x < 0) & (y < 0), np.pi + phi, phi)
    phi = np.where((x >= 0) & (y <= 0), np.pi + phi, phi)
    phi = np.where((x >= 0) & (y > 0), 2 * np.pi - phi, phi)
    phi = np.degrees(phi)
    ln = np.floor(phi / DD + 0.5).astype(np.int64) + 1
    lm = np.floor(r1 + 0.5).astype(np.int64) + 1
    if centered:
        dr, da = r1 - (lm - 1), phi - (ln - 1) * DD
    else:
        dr, da = r1 - lm, phi - ln * DD
    mp1, np1, mm1, nm1 = lm + 1, ln + 1, lm - 1, ln - 1
    mp1 = np.where(mp1 > im, im, mp1)
    np1 = np.where(np1 > LN, np1 - LN, np1)
    mm1 = np.where(mm1 < 1, 1, mm1)
    nm1 = np.where(nm1 < 1, LN - nm1, nm1)
    ln = np.where(ln > LN, ln - LN, ln)
    lm = np.where(lm > im, im, lm)
    a, a2 = da / DD, (da / DD) ** 2
    # u = U0 + d1*dr + d2*da + d3*dr^2 + d4*da^2 + d5*da*dr with transi's differences
    terms = [(lm, ln, 1.0 - dr ** 2 - a2),
             (mp1, ln, 0.5 * dr + 0.5 * dr ** 2), (mm1, ln, -0.5 * dr + 0.5 * dr ** 2),
             (lm, np1, 0.5 * a + 0.5 * a2), (lm, nm1, -0.5 * a + 0.5 * a2),
             (mp1, np1, 0.125 * a * dr), (mm1, nm1, 0.125 * a * dr),
             (mm1, np1, -0.125 * a * dr), (mp1, nm1, -0.125 * a * dr)]
    idx = np.stack([(r - 1) * LN + (c - 1) for r, c, _ in terms], 1)
    w = np.stack([wt for _, _, wt in terms], 1)
    idx[centre] = 0                 # u1(m0, n0) = uu(1, 1)
    w[centre] = 0.0
    w[centre, 0] = 1.0
    return idx, w


class Decom:
    """decom(fi, fir, nx, nx, lm, mc, 0) for nx x nx windows: Decom(nx, lm, mc)(fi) -> fir."""

    def __init__(self, nx, lm, mc, centered=False):
        if abs(mc) > 99:
            raise ValueError(f"wave number {mc}: should be in [-99, 99]")
        self.nx, self.lm, self.mc = nx, lm, mc
        mm2 = 2 * nx - 1
        self.c = nx - 1                                    # centre of the refined field, 0-based
        # polar sample points: radius i-1 (i = 1..lm), azimuth (j-1)*DD from due north
        r = np.arange(lm, dtype=np.float64)[:, None]
        ph = np.radians(np.arange(LN) * DD)[None, :]
        gm = nx - r * np.sin(ph)                           # j0 - (i-1) sin(phi), along the first index
        gn = nx + r * np.cos(ph)                           # i0 + (i-1) cos(phi)
        self.s_idx, self.s_w = _scinex_weights(gm, gn, mm2, mm2)
        self.t_idx, self.t_w = _transi_weights(lm, nx, centered)
        # azimuthal smoothing over j-2 .. j+3
        S = np.zeros((LN, LN))
        for jr in range(-2, 4):
            S[(np.arange(LN) + jr) % LN, np.arange(LN)] += 1.0 / 6.0
        self.S = S
        # wave numbers of the asymmetric part: out = psi @ P, P[k, i] = dl/pi cos(n (a_k - a_i))
        ang = np.arange(LN) * 2 * np.pi / LN
        dl = 2 * np.pi / LN
        waves = range(1, mc + 1) if mc >= 0 else [abs(mc)]
        P = np.zeros((LN, LN))
        for n in waves:
            P += dl / np.pi * np.cos(n * (ang[:, None] - ang[None, :]))
        self.P = P

    def refine(self, fi):
        n = self.nx
        fd = np.empty((2 * n - 1, 2 * n - 1))
        fd[0::2, 0::2] = fi
        fd[1::2, 1::2] = 0.25 * (fi[:-1, :-1] + fi[1:, :-1] + fi[:-1, 1:] + fi[1:, 1:])
        fd[1::2, 0::2] = 0.5 * (fi[:-1, :] + fi[1:, :])
        fd[0::2, 1::2] = 0.5 * (fi[:, :-1] + fi[:, 1:])
        c = self.c
        for a, b in ((1, 1), (1, 0), (1, -1), (-1, 1), (-1, 0), (-1, -1), (0, 1), (0, -1)):
            fd[c + a, c + b] = 0.4 * fd[c + a, c + b] + 0.6 * fd[c + 2 * a, c + 2 * b]
        return fd

    def polar(self, fi):
        """Steps 1-3: the azimuthally smoothed (lm, LN) cylindrical field."""
        fd = self.refine(np.asarray(fi, np.float64))
        ft0 = (fd.ravel()[self.s_idx] * self.s_w).sum(1).reshape(self.lm, LN)
        ft0[0, :] = fd[self.c, self.c]
        return ft0 @ self.S

    def __call__(self, fi):
        ft = self.polar(fi)
        amean = ft.mean(1)
        if self.mc >= 0:
            sym = amean.copy()                             # transf000: 1-2-1 in radius
            sym[1:-1] = 0.25 * amean[:-2] + 0.5 * amean[1:-1] + 0.25 * amean[2:]
            out = np.repeat(sym[:, None], LN, 1)
            if self.mc > 0:
                out += (ft - amean[:, None]) @ self.P
        else:
            out = (ft - amean[:, None]) @ self.P
        fir = (out.ravel()[self.t_idx] * self.t_w).sum(1)
        return fir.reshape(self.nx, self.nx)
