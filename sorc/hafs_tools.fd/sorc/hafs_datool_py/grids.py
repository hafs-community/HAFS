"""Restart grids, file names and netCDF helpers.

authors and history:
     -- 202102, Fortran sub_grids.f90 and sub_netcdf.f90 created by Yonghui Weng
     -- 202611, Python version created by Yonghui Weng
"""

import os

import numpy as np
import netCDF4 as nc

from .winds import uv_coeff


# ---------------------------------------------------------------- netCDF
def nc_var(ds, name):
    """Variable with the HDF5 chunk cache off: restart chunks are whole levels
    (~40 MB), and partial-level I/O through the cache reads and rewrites the
    whole chunk (4x slower box writes here)."""
    v = ds[name]
    v.set_var_chunk_cache(size=0, nelems=1009, preemption=1.0)
    return v


def open_nc(path, mode="r"):
    ds = nc.Dataset(path, mode)
    ds.set_auto_maskandscale(False)
    return ds


# ---------------------------------------------------------------- longitudes
def nint(x):
    """Fortran nint: round half away from zero."""
    return int(np.sign(x) * np.floor(abs(x) + 0.5))


def center(a):
    """a(int(nx/2), int(ny/2)) in Fortran 1-based indexing; a is (ny, nx)."""
    ny, nx = a.shape
    return float(a[max(1, ny // 2) - 1, max(1, nx // 2) - 1])


def longitude_expand_360to540(lon):
    """Port of longitude_expand_360to540 (hafs_datool_20261022 sub_tools.f90); lon is (ny, nx).

    Makes the domain continuous around its centre longitude, so a domain
    crossing the 0 meridian is not split into [0, east] and [west, 360);
    then keeps lon >= 0 (up to 540 for a domain crossing 0).
    """
    lon = np.array(lon, dtype=np.float64)
    lon_c = np.mod(center(lon), 360.0)
    lon = lon_c + np.mod(lon - lon_c + 180.0, 360.0) - 180.0
    if lon.min() < 0.0:
        lon += 360.0
    return lon


def rtll(rot_lon, rot_lat, cen_lon, cen_lat):
    """Rotated lat-lon to geographic, double precision (hafs_datool_20261022 sub_grids.f90)."""
    dtr = np.pi / 180.0
    tph0 = cen_lat * dtr
    ctph0, stph0 = np.cos(tph0), np.sin(tph0)
    tlm, tph = rot_lon * dtr, rot_lat * dtr
    stph, ctph, ctlm, stlm = np.sin(tph), np.cos(tph), np.cos(tlm), np.sin(tlm)
    aph = np.arcsin(np.clip(stph0 * ctph * ctlm + ctph0 * stph, -1.0, 1.0))
    geo_lon = cen_lon + np.arctan2(ctph * stlm, ctph0 * ctph * ctlm - stph0 * stph) / dtr
    return geo_lon, aph / dtr


# ---------------------------------------------------------------- grids
def grid_var(ds, name):
    """2-D grid variable (grid_lon, grid_lat, grid_lont, grid_latt) as float64; grid_mspec
    files hold it as (time, y, x) with one time, grid_spec as (y, x)."""
    a = np.asarray(ds[name][:], np.float64)
    return a[-1] if a.ndim == 3 else a


def read_grid(path, which):
    """Restart grid lon/lat (ny, nx) for T points, D-grid u points or v points."""
    with nc.Dataset(path) as ds:
        ds.set_auto_mask(False)
        if which == "T":
            return longitude_expand_360to540(grid_var(ds, "grid_lont")), grid_var(ds, "grid_latt")
        lon = longitude_expand_360to540(grid_var(ds, "grid_lon"))
        lat = grid_var(ds, "grid_lat")
    if which == "U":            # edge centres between corners along x: (ny+1, nx)
        return 0.5 * (lon[:, :-1] + lon[:, 1:]), 0.5 * (lat[:, :-1] + lat[:, 1:])
    return 0.5 * (lon[:-1, :] + lon[1:, :]), 0.5 * (lat[:-1, :] + lat[1:, :])


class Grid:
    """lon/lat (ny, nx) of a restart grid for T points, D-grid u points (ny+1, nx), v points (ny, nx+1)."""

    def __init__(self, path):
        self.path = path
        with open_nc(path) as ds:
            self.lont = longitude_expand_360to540(grid_var(ds, "grid_lont"))
            self.latt = grid_var(ds, "grid_latt")
            self.lon = longitude_expand_360to540(grid_var(ds, "grid_lon"))
            self.lat = grid_var(ds, "grid_lat")
        self.ny, self.nx = self.latt.shape
        if self.lat.shape != (self.ny + 1, self.nx + 1):
            raise ValueError(f"{path}: grid_lat {self.lat.shape} does not match grid_latt {self.latt.shape}")
        self._C = None

    def shape(self, g):
        return {"T": (self.ny, self.nx), "U": (self.ny + 1, self.nx), "V": (self.ny, self.nx + 1)}[g]

    def stagger(self, shape):
        """T, U or V for a field of horizontal shape (ny, nx), None if it fits none."""
        for g in ("T", "U", "V"):
            if tuple(shape) == self.shape(g):
                return g
        return None

    def lonlat(self, g):
        if g == "T":
            return self.lont, self.latt
        if g == "U":     # edge centres between corners along x
            return 0.5 * (self.lon[:, :-1] + self.lon[:, 1:]), 0.5 * (self.lat[:, :-1] + self.lat[:, 1:])
        return 0.5 * (self.lon[:-1, :] + self.lon[1:, :]), 0.5 * (self.lat[:-1, :] + self.lat[1:, :])

    def uv_coeff(self):
        if self._C is None:
            self._C = uv_coeff(self.lon, self.lat)
        return self._C


# ---------------------------------------------------------------- file names
# date: restart file prefix yyyymmdd.hh0000; tile 1 = parent, n = nest0n.tilen
def ymdh(date):
    """yyyymmdd.hh0000 -> yyyy_mm_dd_hh (grid_mspec file names)."""
    return f"{date[0:4]}_{date[4:6]}_{date[6:8]}_{date[9:11]}"


def restart_file(d, date, name, tile):
    """{date}.{name}.tile1.nc (fv_core.res, fv_tracer.res, fv_srf_wnd.res), else {date}.{name}.nc
    (phy_data, sfc_data) for the parent; {date}.{name}.nest0n.tilen.nc for nest n. fv_* files of the
    parent are always .tile1.nc: {date}.fv_core.res.nc is the axis/ak/bk file, not the data."""
    if tile == 1:
        f = f"{d}/{date}.{name}.tile1.nc"
        return f if os.path.exists(f) or name.startswith("fv_") else f"{d}/{date}.{name}.nc"
    return f"{d}/{date}.{name}.nest{tile:02d}.tile{tile}.nc"


def grid_file(d, ymdh_, tile):
    """grid_mspec (the grid at this date, written for moving nests) when it exists, else grid_spec
    (the grid at the forecast start); ymdh_ = yyyy_mm_dd_hh."""
    if tile == 1:
        f, g = f"{d}/grid_mspec_{ymdh_}.nc", f"{d}/grid_spec.nc"
    else:
        f, g = f"{d}/grid_mspec.nest{tile:02d}_{ymdh_}.tile{tile}.nc", f"{d}/grid_spec.nest{tile:02d}.tile{tile}.nc"
    return f if os.path.exists(f) else g


def domain_files(d, date, nd):
    """File names of domain nd (1 = parent, n = nest0n.tilen) of the restart folder d."""
    suffix = "" if nd == 1 else f".nest{nd:02d}.tile{nd}"
    return dict(grid=grid_file(d, ymdh(date), nd),
                grid2=(f"{d}/grid_mspec_{ymdh(date)}.nc" if nd == 1 else
                       f"{d}/grid_mspec.nest{nd:02d}_{ymdh(date)}.tile{nd}.nc"),
                atmos=f"{d}/atmos_static{suffix}.nc",
                fvcore=f"{d}/{date}.fv_core.res{'' if nd == 1 else f'.nest{nd:02d}'}.nc",
                core=restart_file(d, date, "fv_core.res", nd),
                tracer=restart_file(d, date, "fv_tracer.res", nd),
                sfc=restart_file(d, date, "sfc_data", nd))


def restart_files(out_dir, date, nestdoms):
    """domain_files of domain nestdoms + 1 (0: parent, 1: nest02, ...), the former hafsvi_postproc name."""
    return domain_files(out_dir, date, nestdoms + 1)
