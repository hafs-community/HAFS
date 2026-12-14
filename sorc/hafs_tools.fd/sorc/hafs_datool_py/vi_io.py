"""Data, MPI layouts and files of the HAFS VI (hafsvi_preproc, vi_storm, hafsvi_postproc).

authors and history:
     -- 202611, created by Yonghui Weng
     -- 202611, netCDF VI files and the in-memory VI state of the fused VI (vi_storm), by Yonghui Weng

Arrays are numpy C order: a 3-D field is (level, j, i), level 0 the LOWEST model level (bottom-up, as
the VI works), ak/bk top-down as in fv_core.

VI files (netCDF, classic CDF-5 format, NETCDF3_64BIT_DATA): the VI input of a storm written by
hafsvi_preproc (vi_inp_{res}_{id}.nc), the VI analysis (storm_anl.nc) and the intermediate states of
vi_storm --diag_dir. One schema (VARS); dimensions lev (nz), ilev (nz+1), y, x; global attributes give
the rotated lat-lon grid (rot_lon1, rot_lat1, rot_lon2, rot_lat2: grid extent in rotated degrees; cen_lon,
cen_lat: its centre). The classic format puts every variable at a fixed offset given in the header
(nc_offsets), so many MPI ranks or worker processes write their rows/levels of one file at the same time
(netCDF4-python here has no working parallel HDF5 writes; the classic format has no compression). nc_create
writes the header itself: netCDF4-python rewrites the whole data area of a classic file at every definition.

Two MPI layouts (vi_io.comm()):
  rows    each rank holds rows j0:j1 of every level (column work: vertical interpolation);
  levels  each rank holds whole 2-D slabs of its block of levels or fields (horizontal work).
rows_to_levels / levels_to_rows move a stack of fields between them (MPI_Alltoallv), Rows.window gives a
rank any block of rows and columns.

ViData is the VI state passed between the VI stages: the grid on every rank, the 3-D fields by rows,
read from its netCDF file on first use. StormPert and StormSym carry what split and anl_pert pass on.
ViNC reads VI files slab by slab (hafsvi_postproc). RecFile reads the big-endian Fortran sequential fix
files of the VI (fix_vi/hafs_storm_*).
"""

import os
from dataclasses import dataclass, replace

os.environ.setdefault("HDF5_USE_FILE_LOCKING", "FALSE")   # before HDF5 loads

import numpy as np
import netCDF4 as nc

from . import parallel as par

F4 = np.float32

# ---------------------------------------------------------------- the VI file schema
# name: (dimensions, units, long name)
VARS = {
    "lon": (("y", "x"), "degrees_east", "longitude"),
    "lat": (("y", "x"), "degrees_north", "latitude"),
    "ak": (("ilev",), "Pa", "hybrid coefficient ak of the interfaces (top-down, as fv_core)"),
    "bk": (("ilev",), "1", "hybrid coefficient bk of the interfaces (top-down, as fv_core)"),
    "pfull": (("lev", "y", "x"), "Pa", "pressure of the model levels"),
    "t": (("lev", "y", "x"), "K", "temperature"),
    "q": (("lev", "y", "x"), "kg kg-1", "specific humidity"),
    "u": (("lev", "y", "x"), "m s-1", "eastward wind"),
    "v": (("lev", "y", "x"), "m s-1", "northward wind"),
    "w": (("lev", "y", "x"), "m s-1", "vertical velocity"),
    "z": (("ilev", "y", "x"), "m", "height of the interfaces"),
    "phalf": (("ilev", "y", "x"), "Pa", "pressure of the interfaces"),
    "land": (("y", "x"), "1", "land-sea mask"),
    "zorl": (("y", "x"), "m", "surface roughness"),
    "f10m": (("y", "x"), "1", "ratio of the 10-m wind to the lowest model level wind"),
    "qc": (("lev", "y", "x"), "kg kg-1", "cloud liquid water"),
    "qr": (("lev", "y", "x"), "kg kg-1", "rain water"),
    "qi": (("lev", "y", "x"), "kg kg-1", "cloud ice"),
    "qs": (("lev", "y", "x"), "kg kg-1", "snow"),
    "qg": (("lev", "y", "x"), "kg kg-1", "graupel"),
    "nci": (("lev", "y", "x"), "kg-1", "ice number concentration"),
    "ncr": (("lev", "y", "x"), "kg-1", "rain number concentration"),
}
ATM = ("pfull", "t", "q", "u", "v", "w", "z", "phalf")        # the atmosphere of every VI state
SURFACE = ("land", "zorl", "f10m")                            # the VI input only
GRID_ATTRS = ("rot_lon1", "rot_lat1", "rot_lon2", "rot_lat2", "cen_lon", "cen_lat")


def cloud_names(vi_cloud):
    """The cloud variables of vi_cloud 0 (none), 1 (GFDL) or 2 (Thompson)."""
    return {0: (), 1: ("qc", "qr", "qi", "qs", "qg"), 2: ("qc", "qr", "qi", "qs", "qg", "nci", "ncr")}[int(vi_cloud)]


def nlevels(name, nz):
    dims = VARS[name][0]
    return nz + 1 if dims[0] == "ilev" else (nz if dims[0] == "lev" else 0)


# ---------------------------------------------------------------- classic netCDF files, parallel writes
def _cdf5_header(dims, attrs, variables):
    """A CDF-5 (NETCDF3_64BIT_DATA) header: dims [(name, size)], attrs {name: value}, variables
    [(name, dim names, attrs, data offset)] of float32 (big-endian). Returns the header bytes."""
    def i4(v):
        return int(v).to_bytes(4, "big")

    def i8(v):
        return int(v).to_bytes(8, "big")

    def pad(b):
        return b + b"\0" * (-len(b) % 4)

    def name(n):
        b = n.encode()
        return i8(len(b)) + pad(b)

    def att_list(a):
        if not a:
            return i4(0) + i8(0)
        out = i4(0x0C) + i8(len(a))
        for k, v in a.items():
            if isinstance(v, str):
                t, b, n = 2, v.encode(), len(v.encode())
            else:
                arr = np.atleast_1d(np.asarray(v))
                if arr.dtype.kind == "f":
                    t, dt = (5, ">f4") if arr.dtype == np.float32 else (6, ">f8")
                else:
                    t, dt = (4, ">i4") if arr.dtype.itemsize <= 4 else (10, ">i8")
                b, n = arr.astype(dt).tobytes(), arr.size
            out += name(k) + i4(t) + i8(n) + pad(b)
        return out

    dim_id = {d: n for n, (d, _) in enumerate(dims)}
    size = dict(dims)
    out = b"CDF\x05" + i8(0) + i4(0x0A) + i8(len(dims))
    for d, n in dims:
        out += name(d) + i8(n)
    out += att_list(attrs)
    out += i4(0x0B) + i8(len(variables))
    for vname, vdims, vattrs, begin in variables:
        out += name(vname) + i8(len(vdims)) + b"".join(i8(dim_id[d]) for d in vdims)
        out += att_list(vattrs) + i4(5) + i8(4 * int(np.prod([size[d] for d in vdims]))) + i8(begin)
    return out


def nc_create(path, nx, ny, nz, names, attrs, small=None):
    """Create the VI file path (CDF-5) with the variables names (and lon, lat, ak, bk) and the global
    attributes attrs, write the small variables small {name: array} and return the data offsets
    {name: offset}. Called by one process; the others then write their parts with nc_put.
    The header is written here (netCDF4-python would rewrite the data area at every definition of a
    classic file); the data area is allocated, not written."""
    names = list(dict.fromkeys(["lon", "lat", "ak", "bk", *names]))
    dims = [("lev", nz), ("ilev", nz + 1), ("y", ny), ("x", nx)]
    size = dict(dims)
    attrs = dict(attrs, level_order="bottom-up: lev and ilev index 0 is the lowest model level (ak, bk top-down)")
    nbytes = {n: 4 * int(np.prod([size[d] for d in VARS[n][0]])) for n in names}

    def layout(start):
        offs, pos = {}, start
        for n in names:
            offs[n] = pos
            pos += nbytes[n]
        return offs, pos
    var_attrs = {n: dict(units=VARS[n][1], long_name=VARS[n][2]) for n in names}
    hlen = len(_cdf5_header(dims, attrs, [(n, VARS[n][0], var_attrs[n], 0) for n in names]))
    offs, end = layout(hlen)
    head = _cdf5_header(dims, attrs, [(n, VARS[n][0], var_attrs[n], offs[n]) for n in names])
    with open(path, "wb") as f:
        f.write(head)
        f.truncate(end)
    fd = os.open(path, os.O_WRONLY)
    try:
        for n, a in (small or {}).items():
            nc_put(fd, offs[n], np.asarray(a, F4))
    finally:
        os.close(fd)
    return offs


def nc_offsets(path):
    """{variable: data offset} of a classic netCDF file (CDF-1, -2 or -5), from its header."""
    with open(path, "rb") as f:
        head = f.read(1 << 20)
    if head[:3] != b"CDF" or head[3] not in (1, 2, 5):
        raise IOError(f"{path}: not a classic netCDF file")
    ver = head[3]
    pos = 4
    def num(nbytes):
        nonlocal pos
        v = int.from_bytes(head[pos:pos + nbytes], "big")
        pos += nbytes
        return v
    nn = 8 if ver == 5 else 4                       # NON_NEG / nelems size
    size = {1: 1, 2: 1, 3: 2, 4: 4, 5: 4, 6: 8, 7: 1, 8: 2, 9: 4, 10: 8, 11: 8}
    def name():
        n = num(nn)
        s = head[pos:pos + n].decode()
        skip(n)
        return s
    def skip(n):
        nonlocal pos
        pos += (n + 3) // 4 * 4
    def atts():
        num(4)
        for _ in range(num(nn)):
            name()
            t = num(4)
            skip(num(nn) * size[t])
    num(nn)                                        # numrecs
    num(4)                                         # dimensions
    for _ in range(num(nn)):
        name()
        num(nn)
    atts()                                         # global attributes
    num(4)
    out = {}
    for _ in range(num(nn)):
        vname = name()
        for _ in range(num(nn)):
            num(nn)
        atts()
        num(4)                                     # nc_type
        num(nn)                                    # vsize
        out[vname] = num(8 if ver in (2, 5) else 4)
    return out


def nc_put(fd, off, a):
    """Write the values a (float32, C order) at byte offset off of an open classic file (big-endian)."""
    os.pwrite(fd, np.ascontiguousarray(a, ">f4").tobytes(), off)


# ---------------------------------------------------------------- MPI layouts
def comm():
    if par.comm is None:
        par.init()
    return par.comm


def block(n, nproc, rank):
    """Block [lo, hi) of 0..n-1 of a rank (the first n % nproc ranks get one more)."""
    q, m = divmod(n, nproc)
    lo = rank * q + min(rank, m)
    return lo, lo + q + (1 if rank < m else 0)


class Rows:
    """Row decomposition of an (ny, nx) grid over the ranks."""

    def __init__(self, ny, nx):
        c = comm()
        self.ny, self.nx = ny, nx
        self.nproc, self.rank = c.Get_size(), c.Get_rank()
        if self.nproc > ny:
            raise ValueError(f"{self.nproc} MPI ranks for {ny} rows: use at most {ny} ranks")
        self.bounds = [block(ny, self.nproc, r) for r in range(self.nproc)]
        self.j0, self.j1 = self.bounds[self.rank]
        self.nr = self.j1 - self.j0

    def gather2d(self, a):
        """Full (ny, nx) field on every rank from each rank's rows a (nr, nx)."""
        c = comm()
        a = np.ascontiguousarray(a)
        out = np.empty((self.ny, self.nx), a.dtype)
        counts = [(b - a_) * self.nx for a_, b in self.bounds]
        displs = [a_ * self.nx for a_, _ in self.bounds]
        c.Allgatherv(a, [out, counts, displs, _mpi_type(a.dtype)])
        return out

    def owner(self, j):
        """Rank holding row j (0-based)."""
        for r, (a, b) in enumerate(self.bounds):
            if a <= j < b:
                return r
        raise IndexError(j)

    def window(self, a, r0, r1, c0, c1):
        """Rows r0:r1, columns c0:c1 of the row field a (nlev, nr, nx) on this rank (each rank its own
        window; collective)."""
        c = comm()
        reqs = c.allgather((r0, r1, c0, c1))
        send = []
        for q0, q1, d0, d1 in reqs:
            a0, a1 = max(q0, self.j0), min(q1, self.j1)
            send.append(np.ascontiguousarray(a[:, a0 - self.j0:a1 - self.j0, d0:d1])
                        if a0 < a1 and d0 < d1 else None)
        out = np.zeros((a.shape[0], max(r1 - r0, 0), max(c1 - c0, 0)), a.dtype)
        for (b0, _), part in zip(self.bounds, c.alltoall(send)):
            if part is not None:
                s0 = max(r0, b0) - r0
                out[:, s0:s0 + part.shape[1]] = part
        return out


def _mpi_type(dt):
    MPI = par.MPI
    return {np.dtype(np.float32): MPI.FLOAT, np.dtype(np.float64): MPI.DOUBLE,
            np.dtype(np.int32): MPI.INT, np.dtype(np.int64): MPI.INT64_T}[np.dtype(dt)]


def rows_to_levels(rows, a):
    """(nf, nr, nx) rows of nf fields -> (my fields, ny, nx) whole slabs of this rank's block of
    fields (block(nf, nproc, rank)); returns (array, (f0, f1))."""
    c = comm()
    nf = a.shape[0]
    nx = rows.nx
    fb = [block(nf, rows.nproc, r) for r in range(rows.nproc)]
    f0, f1 = fb[rows.rank]
    a = np.ascontiguousarray(a)
    # send: to rank r its fields, my rows (contiguous: field-major)
    scounts = [(b - a_) * rows.nr * nx for a_, b in fb]
    sdispl = [a_ * rows.nr * nx for a_, _ in fb]
    rcounts = [(f1 - f0) * (b - a_) * nx for a_, b in rows.bounds]
    rdispl = np.concatenate([[0], np.cumsum(rcounts)[:-1]]).tolist()
    buf = np.empty(sum(rcounts), a.dtype)
    t = _mpi_type(a.dtype)
    c.Alltoallv([a, scounts, sdispl, t], [buf, rcounts, rdispl, t])
    out = np.empty((f1 - f0, rows.ny, nx), a.dtype)
    for r, (j0, j1) in enumerate(rows.bounds):
        out[:, j0:j1, :] = buf[rdispl[r]:rdispl[r] + rcounts[r]].reshape(f1 - f0, j1 - j0, nx)
    return out, (f0, f1)


def levels_to_rows(rows, a, nf):
    """Inverse of rows_to_levels: (my fields, ny, nx) -> (nf, nr, nx)."""
    c = comm()
    nx = rows.nx
    fb = [block(nf, rows.nproc, r) for r in range(rows.nproc)]
    f0, f1 = fb[rows.rank]
    send = np.concatenate([np.ascontiguousarray(a[:, j0:j1, :]).ravel() for j0, j1 in rows.bounds]) \
        if a.size else np.empty(0, a.dtype)
    scounts = [(f1 - f0) * (b - a_) * nx for a_, b in rows.bounds]
    sdispl = np.concatenate([[0], np.cumsum(scounts)[:-1]]).tolist()
    rcounts = [(b - a_) * rows.nr * nx for a_, b in fb]
    rdispl = [a_ * rows.nr * nx for a_, _ in fb]
    out = np.empty((nf, rows.nr, nx), a.dtype)
    t = _mpi_type(a.dtype)
    c.Alltoallv([send, scounts, sdispl, t], [out, rcounts, rdispl, t])
    return out


def allgather_levels(a, nf):
    """(my fields, ...) of this rank's block(nf) -> (nf, ...) on every rank."""
    return np.concatenate([p for p in comm().allgather(np.ascontiguousarray(a)) if p.shape[0]], axis=0) \
        .reshape((nf,) + a.shape[1:])


# ---------------------------------------------------------------- the VI state
@dataclass
class ViGrid:
    """The rotated lat-lon VI grid: extent (rotated deg) and centre of the rotation (float32, as the VI
    computes with them), geographic lon/lat (ny, nx) and the hybrid coefficients (nz+1, top-down)."""
    nx: int
    ny: int
    nz: int
    rot_lon1: np.float32
    rot_lat1: np.float32
    rot_lon2: np.float32
    rot_lat2: np.float32
    cen_lon: np.float32
    cen_lat: np.float32
    lon: np.ndarray
    lat: np.ndarray
    ak: np.ndarray
    bk: np.ndarray

    def attrs(self):
        return {k: F4(getattr(self, k)) for k in GRID_ATTRS}


class ViData:
    """A VI state: the grid (every rank) and the fields, 3-D by rows j0:j1 of this rank (2-D surface fields
    whole), read from the file path on first use (or set by the VI stages). i360 is the longitude
    convention of the VI stages (180: -180..180, 360: 0..360, 720: shifted by -360 near 0E)."""

    def __init__(self, grid, rows=None, path=None, fields=None, i360=None, attrs=None):
        self.grid = grid
        self.rows = rows or Rows(grid.ny, grid.nx)
        self.path = path
        self.f = dict(fields or {})
        self.i360 = i360
        self.attrs = dict(attrs or {})

    @classmethod
    def open(cls, path, rows=None):
        with nc.Dataset(path) as ds:
            ds.set_auto_mask(False)
            nz, ny, nx = ds.dimensions["lev"].size, ds.dimensions["y"].size, ds.dimensions["x"].size
            g = ViGrid(nx, ny, nz, *(F4(ds.getncattr(k)) for k in GRID_ATTRS),
                       lon=np.asarray(ds["lon"][:], F4), lat=np.asarray(ds["lat"][:], F4),
                       ak=np.asarray(ds["ak"][:], F4), bk=np.asarray(ds["bk"][:], F4))
            attrs = {k: ds.getncattr(k) for k in ds.ncattrs() if k not in GRID_ATTRS}
            names = set(ds.variables)
        vd = cls(g, rows, path, attrs=attrs)
        vd.in_file = names
        return vd

    def has(self, name):
        return name in self.f or name in getattr(self, "in_file", ())

    def __getitem__(self, name):
        if name not in self.f:
            if not self.has(name):
                raise KeyError(f"{name} not in the VI state" + (f" ({self.path})" if self.path else ""))
            with nc.Dataset(self.path) as ds:
                ds.set_auto_mask(False)
                v = ds[name]
                rows = self.rows
                a = v[:, rows.j0:rows.j1, :] if v.ndim == 3 else v[:]
            self.f[name] = np.asarray(a, F4)
        return self.f[name]

    def __setitem__(self, name, a):
        self.f[name] = a

    def drop(self, *names):
        for n in names:
            self.f.pop(n, None)

    def copy(self, names):
        """A new state with the same grid, rows and i360 and copies of the fields names."""
        return ViData(replace(self.grid), self.rows, None, {n: self[n].copy() for n in names}, self.i360,
                      self.attrs)

    def full(self, name):
        """A whole field (lev, ny, nx) or (ny, nx) on every rank: read from the file, or gathered."""
        if name not in self.f and self.has(name):
            with nc.Dataset(self.path) as ds:
                ds.set_auto_mask(False)
                return np.asarray(ds[name][:], F4)
        a = self[name]
        return a if a.ndim == 2 else np.stack([self.rows.gather2d(x) for x in a])

    def write(self, path, names, attrs=None):
        """Write the fields names to the VI file path from all ranks (collective)."""
        c = comm()
        g, rows = self.grid, self.rows
        names = [n for n in names if n not in ("lon", "lat", "ak", "bk")]
        offs = None
        if rows.rank == 0:
            a = dict(g.attrs(), **{k: v for k, v in self.attrs.items() if k not in GRID_ATTRS}, **(attrs or {}))
            if self.i360 is not None:
                a["i360"] = np.int32(self.i360)
            small = dict(lon=g.lon, lat=g.lat, ak=g.ak, bk=g.bk)
            small.update({n: self[n] for n in names if self[n].ndim == 2 and n in SURFACE})
            offs = nc_create(path, g.nx, g.ny, g.nz, names, a, small)
        offs = c.bcast(offs, root=0)
        fd = os.open(path, os.O_WRONLY)
        try:
            npt = g.nx * g.ny
            for n in names:
                if n in SURFACE:
                    continue
                a = self[n]
                for k in range(a.shape[0]):
                    if rows.nr:
                        nc_put(fd, offs[n] + 4 * (k * npt + rows.j0 * g.nx), a[k])
        finally:
            os.close(fd)
        c.Barrier()


@dataclass
class StormPert:
    """The storm perturbation of split (storm_pert), on the pressure levels pcst, in the box (0-based,
    inclusive) i0:i1, j0:j1 of the VI grid; anl_pert smooths it in place. Fields (kmx, by, bx), q in kg/kg;
    t_env the environment temperature on pcst (rows of this rank), slp_env the environment SLP (whole)."""
    name: str
    pcst: np.ndarray
    clon_new: float
    clat_new: float
    clon_nhc: float
    clat_nhc: float
    box: tuple
    slp: np.ndarray
    t: np.ndarray
    u: np.ndarray
    v: np.ndarray
    q: np.ndarray
    slp_env: np.ndarray
    t_env: np.ndarray
    rmn: float                          # mean filter radius of the separation (deg): storm_radius

    def full2d(self, b, ny, nx):
        a = np.zeros((ny, nx), b.dtype)
        i0, i1, j0, j1 = self.box
        a[j0:j1 + 1, i0:i1 + 1] = b
        return a


@dataclass
class StormSym:
    """anl_pert's axisymmetric storm and size correction (storm_sym, storm_size_p, iteration) for
    anl_combine."""
    radius: np.ndarray                  # (ir1,) deg
    ir_1: int
    clon: float
    clat: float
    u_2s1: np.ndarray                   # (kmx, ir1)
    t_2s: np.ndarray
    slp_2s: np.ndarray                  # (2, ir1)
    cft: np.ndarray
    pw: np.ndarray
    aaa: np.float32
    bbb: np.float32
    fact_p: np.float32
    prmax: np.float32
    rad_1: np.float32
    n_smth: int


# ---------------------------------------------------------------- reading VI files slab by slab
class ViNC:
    """A VI file (VI input or analysis) read slab by slab, e.g. by hafsvi_postproc's worker processes
    (each process opens the file once)."""

    def __init__(self, path):
        self.path = path
        with nc.Dataset(path) as ds:
            self.nz, self.ny, self.nx = (ds.dimensions[d].size for d in ("lev", "y", "x"))
            self.lon1, self.lat1, self.lon2, self.lat2, self.cen_lon, self.cen_lat = \
                (float(ds.getncattr(k)) for k in GRID_ATTRS)
            self.vars = set(ds.variables)
        self._ds, self._pid = None, None

    def _dataset(self):
        if self._pid != os.getpid():
            self._ds = nc.Dataset(self.path)
            self._ds.set_auto_mask(False)
            self._pid = os.getpid()
        return self._ds

    def __getstate__(self):
        return dict(self.__dict__, _ds=None, _pid=None)

    def slabs(self, name, k0, n=1):
        """n horizontal slabs of variable name from level k0 (0-based, 0 = lowest)."""
        return np.asarray(self._dataset()[name][k0:k0 + n], np.float32)

    def field(self, name):
        return np.asarray(self._dataset()[name][:], np.float32)

    def lonlat(self):
        """hlon, hlat, vlon, vlat (float64; the VI grid is an A grid, so h = v) as in hafsvi_postproc
        (hafs_datool_20261022).

        The file's lon/lat come from a single-precision rtll with up to ~0.06 deg noise near the
        rotated grid's central meridian, so the grid is recomputed in double precision from the
        attributes (rot_lon1, ..., cen_lat) when it matches the file's. Longitudes are then shifted by
        +360 if any is negative.
        """
        from .grids import rtll
        lon, lat = self.field("lon").astype(np.float64), self.field("lat").astype(np.float64)
        rot_lon = self.lon1 + (self.lon2 - self.lon1) / (self.nx - 1) * np.arange(self.nx)
        rot_lat = self.lat1 + (self.lat2 - self.lat1) / (self.ny - 1) * np.arange(self.ny)
        glon, glat = rtll(rot_lon[None, :], rot_lat[:, None], self.cen_lon, self.cen_lat)
        dlon = np.abs(np.mod(glon - lon + 180.0, 360.0) - 180.0).max()
        dlat = np.abs(glat - lat).max()
        if dlon < 0.2 and dlat < 0.01:
            lon, lat = glon, glat
        else:
            print(f"WARNING: {self.path}: grid differs from the rotated lat-lon grid of its attributes "
                  f"(max dlon {dlon:.3f}, dlat {dlat:.3f} deg), using the file's lon/lat", flush=True)
        if lon.min() < 0.0:
            lon = lon + 360.0
        return lon, lat, lon.copy(), lat.copy()


# ---------------------------------------------------------------- Fortran sequential fix files
class RecFile:
    """Big-endian Fortran sequential file (the VI fix files): record offsets and lengths."""

    def __init__(self, path):
        self.path = path
        self.recs = []                       # (data offset, nbytes)
        size = os.path.getsize(path)
        with open(path, "rb") as f:
            off = 0
            while off < size:
                f.seek(off)
                n = int(np.frombuffer(f.read(4), ">i4")[0])
                if n < 0:
                    raise IOError(f"{path}: record over 2 GB at byte {off} (not supported)")
                f.seek(off + 4 + n)
                if int(np.frombuffer(f.read(4), ">i4")[0]) != n:
                    raise IOError(f"{path}: bad record marker at byte {off}")
                self.recs.append((off + 4, n))
                off += n + 8

    def raw(self, rec, dtype, count=None):
        """The values of record rec (0-based) as dtype (e.g. '>i4', '>f4', '>f8')."""
        off, n = self.recs[rec]
        dt = np.dtype(dtype)
        cnt = n // dt.itemsize if count is None else count
        with open(self.path, "rb") as f:
            f.seek(off)
            return np.fromfile(f, dt, count=cnt)
