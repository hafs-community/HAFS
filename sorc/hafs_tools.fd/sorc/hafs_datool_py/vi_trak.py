"""
HAFS VI track files: the model track of a storm for vi_split (hafs_vi create_trak_init.f90 and
create_trak_guess.f90, and the atcfunix filtering of exhafs_atm_vi.sh).

authors and history:
     -- Fortran create_trak_init/guess (HWRF/HAFS VI); revised by Chuan-Kai Wang, JungHoon Shin
     -- 202611, Python version created by Yonghui Weng

    trak_lines = atcfunix_storm(path_of_trak_atcfunix_all, "AL", "12")   # trak.atcfunix.tmp
    line = create_trak_init(tcvital_line, trak_lines, "12L")           # trak.fnl.all (cold start)
    line = create_trak_guess(tcvital_line, trak_lines, "12L")          # trak.fnl.all (prior forecast, 3-9 h)
    vmax = track_vmax(trak_lines, "AL", "12", "2024100518", 0)         # m/s (as the script: kt x 0.514444, rounded)

trak.fnl.all line (FORMAT '72HDAS',I6,I2,14I5,'   0   0   0   0   0   0',1x,A): date YYMMDD, hour and
the (lat, lon) in 0.1 deg (S and W negative) at 3, 4, ..., 9 h (create_trak_init: the analysis position 7 times).
"""

import os

BASINS = {"L": "AL", "W": "WP", "E": "EP", "C": "CP", "A": "IO", "B": "IO", "P": "SH", "S": "SH", "Q": "SL"}


def _int(s):
    s = s.strip()
    return int(s) if s else 0


def atcfunix_storm(path, basin2, num):
    """The lines of one storm in a trak.atcfunix.all, with the basin renaming and the 0/180-deg longitude
    fixes of the script (trak.atcfunix.tmp); [] if the file does not exist."""
    if not path or not os.path.exists(path):
        return []
    out = []
    with open(path) as fh:
        for line in fh:
            for a, b in (("AA", "IO"), ("BB", "IO"), ("SP", "SH"), ("SI", "SH"), ("SQ", "SL")):
                if line.startswith(a):
                    line = b + line[2:]
            line = line.replace("1800W", "1800E").replace("0000W", "0000E")
            if line.startswith(f"{basin2.upper()}, {num},"):
                out.append(line)
    return out


def track_vmax(lines, basin2, num, cdate, fhr):
    """Vmax (m/s, rounded) of the 34-kt line at the forecast hour fhr (columns 48-51, kt), 0 if none."""
    head = f"{basin2.upper()}, {num}, {cdate}, "
    for line in lines:
        if line.startswith(head) and line[30:34] == f"{fhr:03d}," and "34, NEQ," in line:
            try:
                kt = float(line[47:51])
            except ValueError:
                return 0
            return int(round(kt * 0.514444))
    return 0


def _vital(line):
    """FORMAT(5x,A3,13x,I6,1x,I2,3x,I3,A1,1x,I4,A1): date, hour, lat, lon (0.1 deg, S/W negative), ew."""
    L = line.rstrip("\n").ljust(43)
    idat, ihour, lat, ns, lon, ew = _int(L[21:27]), _int(L[28:30]), _int(L[33:36]), L[36], _int(L[38:42]), L[42]
    if ns == "S":
        lat = -lat
    if ew == "W":
        lon = -lon
    return idat, ihour, lat, lon, ew


def _trak(line):
    """FORMAT(A2,2x,A2,4x,I6,I2,12x,I3,2x,I3,A1,2x,I4,A1); None at a read error (ends the Fortran loop)."""
    L = line.rstrip("\n").ljust(46)
    try:
        return (L[0:2], L[4:6], _int(L[10:16]), _int(L[16:18]), _int(L[30:33]), _int(L[35:38]), L[38],
                _int(L[41:45]), L[45])
    except ValueError:
        return None


def _fmt(idat, ihour, lats, lons, storm_id):
    vals = "".join(f"{la:5d}{lo:5d}" for la, lo in zip(lats, lons))
    return f"72HDAS{idat:6d}{ihour:2d}{vals}   0   0   0   0   0   0 {storm_id}\n"


def create_trak_init(vital_line, lines, storm_id):
    """trak.fnl.all of the analysis: the tracker position at hour 0, else the TC-vitals position."""
    basin = BASINS.get(storm_id[2:3], "")
    idat2, ihour2, lat2, lon2, ew2 = _vital(vital_line)
    found = None
    for line in lines:
        t = _trak(line)
        if t is None:
            break
        part1, num, idat, ihour, ifh, lat, ns, lon, ew = t
        if lat == 0:
            lat = 9999                          # the tracker did not find the centre
        if ns == "S":
            lat = -lat
        if ew == "W":
            lon = -lon
        if ew2 == "W" and ew == "E":
            lon -= 3600
        if ew2 == "E" and ew == "W":
            lon += 3600
        if part1 == basin and num == storm_id[:2] and ifh == 0:
            found = (idat, ihour, lat, lon)
            break
    if found is None or abs(found[2]) == 9999 or abs(found[3]) == 9999:
        found = (idat2, ihour2, lat2, lon2)
    idat, ihour, lat, lon = found
    return _fmt(idat, ihour, [lat] * 7, [lon] * 7, storm_id)


def create_trak_guess(vital_line, lines, storm_id):
    """trak.fnl.all of the prior forecast: the tracker positions at 3-9 h (TC vitals at 3, 6, 9 h if missing)."""
    basin = BASINS.get(storm_id[2:3], "")
    idat2, ihour2, lat2, lon2, ew2 = _vital(vital_line)
    lathr, lonhr = [9999] * 7, [9999] * 7
    idat = ihour = 0
    for line in lines:
        t = _trak(line)
        if t is None:
            break
        part1, num, idat, ihour, ifh, lat, ns, lon, ew = t
        if ns == "S":
            lat = -lat
        if ew == "W":
            lon = -lon
        if lat == 0:
            lat = 9999
        if 3 <= ifh <= 9 and part1 == basin and num == storm_id[:2]:
            if ew2 == "W" and ew == "E":
                lon -= 3600
            if ew2 == "E" and ew == "W":
                lon += 3600
            lathr[ifh - 3], lonhr[ifh - 3] = lat, lon
        if ifh >= 9:
            break
    for ih in (0, 3, 6):
        if abs(lathr[ih]) == 9999 or abs(lonhr[ih]) == 9999:
            lathr[ih], lonhr[ih] = lat2, lon2
    return _fmt(idat, ihour, lathr, lonhr, storm_id)
