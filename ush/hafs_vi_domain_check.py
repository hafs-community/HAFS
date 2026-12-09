#!/usr/bin/env python3
"""Check whether the vortex initialization (VI) box around a storm lies inside
a HAFS model domain.

hafs_datool's hafsvi_preproc cuts a square box on a rotated lat-lon grid
centered on the storm (--vortexradius is the full box width in degrees) and
fills it from the model restart files. It does not test whether the box is
covered by the model domain. For a basin-fixed (multistorm) parent domain, a
storm near the lateral boundary can therefore get a box that is partly outside
the domain. This script does that test against the actual model grid.

Usage:
  hafs_vi_domain_check.py GRIDFILE STORM_LON STORM_LAT [--halfwidth DEG]
                          [--margin NCELLS] [--npts N]

Exit status:
  0  the box is inside the domain
  1  the box is (partly) outside the domain
  2  the check could not be done (missing file, variable, or python module)
"""

import argparse
import sys


def box_edge_points(lon0, lat0, halfwidth, npts, np):
    """Return geographic (lon, lat) in degrees of points along the edge of the
    square [-halfwidth, halfwidth]^2 on the rotated lat-lon grid centered at
    (lon0, lat0)."""
    s = np.linspace(-halfwidth, halfwidth, npts)
    h = np.full(npts, float(halfwidth))
    rlon = np.radians(np.concatenate([s, s, -h, h]))
    rlat = np.radians(np.concatenate([-h, h, s, s]))
    # Cartesian coordinates in the rotated frame (storm at x=1, y=0, z=0)
    x = np.cos(rlat) * np.cos(rlon)
    y = np.cos(rlat) * np.sin(rlon)
    z = np.sin(rlat)
    # Rotate back to the geographic frame
    p0 = np.radians(lat0)
    xg = x * np.cos(p0) - z * np.sin(p0)
    zg = x * np.sin(p0) + z * np.cos(p0)
    lat = np.degrees(np.arcsin(np.clip(zg, -1.0, 1.0)))
    lon = lon0 + np.degrees(np.arctan2(y, xg))
    return lon, lat


def main():
    parser = argparse.ArgumentParser(description=__doc__.split('\n')[0])
    parser.add_argument('gridfile', help='grid_spec or grid_mspec file with grid_lont and grid_latt')
    parser.add_argument('lon', type=float, help='storm longitude (degrees east; negative for west)')
    parser.add_argument('lat', type=float, help='storm latitude (degrees north)')
    parser.add_argument('--halfwidth', type=float, default=15.0,
                        help='half width of the VI box in degrees (default: 15)')
    parser.add_argument('--margin', type=int, default=10,
                        help='minimum number of grid cells between the box and the domain edge (default: 10)')
    parser.add_argument('--npts', type=int, default=9,
                        help='number of test points per box side (default: 9)')
    args = parser.parse_args()

    try:
        import numpy as np
        from netCDF4 import Dataset
        with Dataset(args.gridfile) as nc:
            glon = np.ma.filled(np.squeeze(nc.variables['grid_lont'][:]).astype('f8'), np.nan)
            glat = np.ma.filled(np.squeeze(nc.variables['grid_latt'][:]).astype('f8'), np.nan)
    except Exception as exc:  # pylint: disable=broad-except
        print(f'UNKNOWN: cannot read grid from {args.gridfile}: {exc}')
        return 2

    if glon.ndim != 2 or glon.shape != glat.shape or min(glon.shape) <= 2 * args.margin + 1:
        print(f'UNKNOWN: unexpected grid shape {glon.shape} in {args.gridfile}')
        return 2

    ny, nx = glon.shape
    lam = np.radians(glon)
    phi = np.radians(glat)
    gx = np.cos(phi) * np.cos(lam)
    gy = np.cos(phi) * np.sin(lam)
    gz = np.sin(phi)

    plon, plat = box_edge_points(args.lon, args.lat, args.halfwidth, args.npts, np)
    worst = None
    for lo, la in zip(plon, plat):
        if abs(la) > 89.0:
            print(f'OUTSIDE: VI box reaches latitude {la:.1f}')
            return 1
        lam1 = np.radians(lo)
        phi1 = np.radians(la)
        # The nearest grid cell is the one with the largest dot product
        dot = gx * np.cos(phi1) * np.cos(lam1) + gy * np.cos(phi1) * np.sin(lam1) + gz * np.sin(phi1)
        j, i = np.unravel_index(np.nanargmax(dot), dot.shape)
        # A point outside the domain has its nearest cell on the domain edge
        dist = min(i, nx - 1 - i, j, ny - 1 - j)
        if worst is None or dist < worst[0]:
            worst = (dist, lo, la)

    dist, lo, la = worst
    lo = (lo + 180.0) % 360.0 - 180.0
    detail = (f'storm at {args.lon:.1f},{args.lat:.1f}; +/-{args.halfwidth:g} deg box; '
              f'closest box point {lo:.1f},{la:.1f} is {dist} cells from the edge of the '
              f'{nx}x{ny} domain (need {args.margin})')
    if dist < args.margin:
        print(f'OUTSIDE: {detail}')
        return 1
    print(f'INSIDE: {detail}')
    return 0


if __name__ == '__main__':
    sys.exit(main())
