"""FV3 D-grid winds <-> earth winds (sub_wind_process.f90).

authors and history:
     -- 202103, Fortran sub_wind_process.f90 created by Yonghui Weng
     -- 202611, Python version created by Yonghui Weng
     -- 202611, WindRotation: the level-independent arrays computed once per grid (u_ua)
"""

import numpy as np


def uv_coeff(glon, glat):
    """cal_uv_coeff_fv3 (sub_wind_process.f90); glon/glat corners (ny+1, nx+1) in deg.
    Returns cu, su (ny+1, nx) and cv, sv (ny, nx+1), double precision."""
    glon = np.asarray(glon, np.float64)
    glat = np.asarray(glat, np.float64)
    rad = np.pi / 180.0
    x = np.cos(glat * rad) * np.cos(glon * rad)
    y = np.cos(glat * rad) * np.sin(glon * rad)
    z = np.sin(glat * rad)

    def edge(sa, sb):
        rlat = 0.5 * (glat[sa] + glat[sb])
        rlon = 0.5 * (glon[sa] + glon[sb])
        rlon = np.where((glon[sa] - glon[sb]) ** 2 < 180.0 ** 2, rlon, rlon - 180.0)
        xr = np.cos(rlat * rad) * np.cos(rlon * rad)
        yr = np.cos(rlat * rad) * np.sin(rlon * rad)
        zr = np.sin(rlat * rad)
        xu, yu, zu = x[sb] - x[sa], y[sb] - y[sa], z[sb] - z[sa]
        uval = np.sqrt(xu ** 2 + yu ** 2 + zu ** 2)
        ewval = np.sqrt(xr ** 2 + yr ** 2)
        nsval = np.sqrt((xr * zr) ** 2 + (zr * yr) ** 2 + (xr * xr + yr * yr) ** 2)
        c = (-yr * xu + xr * yu) / ewval / uval
        s = (-xr * zr * xu - zr * yr * yu + (xr * xr + yr * yr) * zu) / nsval / uval
        return c, s

    cu, su = edge((slice(None), slice(0, -1)), (slice(None), slice(1, None)))   # (ny+1, nx)
    cv, sv = edge((slice(0, -1), slice(None)), (slice(1, None), slice(None)))   # (ny, nx+1)
    return cu, su, cv, sv


def fv3uv2earth(u, v, C):
    """D-grid u (ny+1, nx), v (ny, nx+1) -> earth u on u points, earth v on v points."""
    cu, su, cv, sv = C
    ny, nx = v.shape[0], u.shape[1]
    J1 = np.minimum(np.arange(ny + 1), ny - 1)
    I1 = np.minimum(np.arange(nx + 1), nx - 1)
    svj, cvj, vj = sv[J1, :nx], cv[J1, :nx], v[J1, :nx]
    ue = (u * svj - vj * su) / (cu * svj - su * cvj)
    sui, cui, ui = su[:ny][:, I1], cu[:ny][:, I1], u[:ny][:, I1]
    ve = (ui * cv - v * cui) / (sui * cv - cui * sv)
    return ue, ve


def earthuv2fv3(ue, ve, C):
    """Inverse of fv3uv2earth (earthuv2fv3 in sub_wind_process.f90)."""
    cu, su, cv, sv = C
    ny, nx = ve.shape[0], ue.shape[1]
    J1 = np.minimum(np.arange(ny + 1), ny - 1)
    I1 = np.minimum(np.arange(nx + 1), nx - 1)
    u = ue * cu + ve[J1, :nx] * su
    v = ue[:ny][:, I1] * cv + ve * sv
    return u, v


class WindRotation:
    """fv3uv2earth and earthuv2fv3 for one grid, with the arrays that do not change from level to
    level (the coefficients at the shifted points and the denominators) computed once, and fewer
    temporary arrays. Bit-identical to the two functions above: same operations in the same order."""

    def __init__(self, C):
        cu, su, cv, sv = C
        self.cu, self.su, self.cv, self.sv = cu, su, cv, sv
        ny, nx = cv.shape[0], cu.shape[1]
        self.ny, self.nx = ny, nx
        J1 = np.minimum(np.arange(ny + 1), ny - 1)
        I1 = np.minimum(np.arange(nx + 1), nx - 1)
        self.svj = sv[J1, :nx]
        self.du = cu * self.svj - su * cv[J1, :nx]
        self.cui = cu[:ny][:, I1]
        self.dv = su[:ny][:, I1] * cv - self.cui * sv

    def _vj(self, v):
        """v (ny, nx+1) -> v[min(j, ny-1), i] on the u points (ny+1, nx)"""
        ny, nx = self.ny, self.nx
        out = np.empty((ny + 1, nx), dtype=np.result_type(v, np.float64))
        out[:ny] = v[:, :nx]
        out[ny] = v[ny - 1, :nx]
        return out

    def _ui(self, u):
        """u (ny+1, nx) -> u[j, min(i, nx-1)] on the v points (ny, nx+1)"""
        ny, nx = self.ny, self.nx
        out = np.empty((ny, nx + 1), dtype=np.result_type(u, np.float64))
        out[:, :nx] = u[:ny]
        out[:, nx] = u[:ny, nx - 1]
        return out

    def to_earth(self, u, v):
        """= fv3uv2earth(u, v, C)"""
        vj = self._vj(v)
        vj *= self.su
        ue = u * self.svj
        ue -= vj
        ue /= self.du
        ui = self._ui(u)
        ui *= self.cv
        ui -= v * self.cui
        ui /= self.dv
        return ue, ui

    def to_fv3(self, ue, ve):
        """= earthuv2fv3(ue, ve, C)"""
        vj = self._vj(ve)
        vj *= self.su
        u = ue * self.cu
        u += vj
        ui = self._ui(ue)
        ui *= self.cv
        ui += ve * self.sv
        return u, ui


def wind_masks(au, av):
    """u, v points whose D-grid value changes when the earth winds change at the u points au and
    v points av: earthuv2fv3 takes u(j,i) from ue(j,i), ve(min(j,ny-1),i), and v(j,i) from
    ue(j,min(i,nx-1)), ve(j,i)."""
    ny, nx = av.shape[0], au.shape[1]
    J1 = np.minimum(np.arange(ny + 1), ny - 1)
    I1 = np.minimum(np.arange(nx + 1), nx - 1)
    return au | av[J1, :nx], av | au[:ny][:, I1]
