"""TC-vitals reader: the storms at a date (get_tc_info / rd_interp_besttrack in sub_tcinfo.f90).

authors and history:
     -- 202102, Fortran sub_tcinfo.f90 created by Yonghui Weng
     -- 202611, Python version created by Yonghui Weng
     -- 20261129, only storm numbers 01-49 and 90-99 are read (valid_storm_id)
"""

import re
from datetime import datetime, timedelta


def valid_storm_id(sid):
    """True for real storm numbers: 01-49 (numbered storms) and 90-99 (invests). Other numbers
    (00, 50-89: test, synthetic or training records such as 62L) are not storms to initialize."""
    sid = sid.strip()
    if len(sid) != 3 or not sid[:2].isdigit() or not sid[2].isalpha():
        return False
    n = int(sid[:2])
    return 1 <= n <= 49 or 90 <= n <= 99


def _vit_time(p):
    return datetime.strptime(p[3] + p[4], "%Y%m%d%H%M")


def _vit_latlon(p):
    lat = int(p[5][:-1]) / 10.0 * (1 if p[5][-1] == "N" else -1)
    lon = int(p[6][:-1]) / 10.0 * (-1 if p[6][-1] == "W" else 1)
    return lat, lon


def _vit_set(line, vals):
    """Replace tokens of a TC-vitals line by index, keeping every column in place."""
    toks = list(re.finditer(r"\S+", line))
    for i in sorted(vals, reverse=True):
        a, b = toks[i].span()
        line = line[:a] + vals[i].rjust(b - a) + line[b:]
    return line


def _vit_center(la, ta, lb, tb, t):
    """Storm centre (lat, lon in -180..180) at t, linear in time between the lines la (time ta) and
    lb (time tb), ta < tb (extrapolation for t > tb), as rd_interp_besttrack; not rounded."""
    w = (t - ta) / (tb - ta)
    (lat_a, lon_a), (lat_b, lon_b) = _vit_latlon(la.split()), _vit_latlon(lb.split())
    lon_b = lon_a + (lon_b - lon_a + 180.0) % 360.0 - 180.0
    lat = lat_a + w * (lat_b - lat_a)
    lon = (lon_a + w * (lon_b - lon_a) + 180.0) % 360.0 - 180.0
    return lat, lon


def _vit_interp(la, ta, lb, tb, t):
    """TC-vitals line at t from the lines la (time ta) and lb (time tb), ta < tb: linear in time
    (extrapolation for t > tb) for lat, lon, pcen and vmax as in rd_interp_besttrack; the other
    fields come from the line nearer to t."""
    pa, pb = la.split(), lb.split()
    w = (t - ta) / (tb - ta)
    lat, lon = _vit_center(la, ta, lb, tb, t)
    base, pbase = (lb, pb) if abs(tb - t) <= abs(t - ta) else (la, pa)
    wid = {i: len(pbase[i]) for i in (5, 6, 9, 12)}
    vals = {3: t.strftime("%Y%m%d"), 4: t.strftime("%H%M"),
            5: f"{int(abs(lat) * 10 + 0.5):0{wid[5] - 1}d}{'N' if lat >= 0 else 'S'}",
            6: f"{int(abs(lon) * 10 + 0.5):0{wid[6] - 1}d}{'E' if lon >= 0 else 'W'}"}
    for i in (9, 12):                                   # pcen (mb), vmax (m/s); skip missing
        va, vb = int(pa[i]), int(pb[i])
        if va > 0 and vb > 0:
            vals[i] = f"{max(int(va + w * (vb - va) + 0.5), 1):0{wid[i]}d}"
    return _vit_set(base, vals)


def read_tcvitals(path, in_date, skipped=None):
    """Storms at in_date (yyyymmddhh) from a TC-vitals file (get_tc_info/rd_interp_besttrack).

    If any record is valid at in_date, the storms of that time are used. Otherwise, for every
    storm with a record in the 6 h before in_date: linear interpolation between that record
    and the storm's next record within 6 h after in_date; without one, extrapolation from the
    record before it (within 6 h), or the record itself if the storm has no earlier one.
    Only storm numbers 01-49 and 90-99 are read (valid_storm_id); the ids of the others with a
    record within 6 h of in_date go into the list skipped, if given. For each storm and time the last line wins. Returns the storms in file order with their
    TC-vitals line: lat, lon from that line (0.1 deg, what the VI reads) and lat_t, lon_t the centre
    of the time interpolation, not rounded (as get_tc_info in the Fortran); lon in -180..180.
    """
    t = datetime.strptime(in_date, "%Y%m%d%H")
    six = timedelta(hours=6)
    recs = {}                                           # storm id -> {time: line}
    with open(path) as fh:
        for line in fh:
            p = line.split()
            if len(p) < 13:
                continue
            try:
                tt = _vit_time(p)
                _vit_latlon(p)
            except ValueError:
                continue
            if not valid_storm_id(p[1]):
                if skipped is not None and abs(tt - t) <= six and p[1] not in skipped:
                    skipped.append(p[1])            # only ids that would have been used at in_date
                continue
            recs.setdefault(p[1], {})[tt] = line.rstrip("\n")
    exact = any(t in r for r in recs.values())
    storms = []
    for sid, r in recs.items():
        if exact:
            if t not in r:
                continue
            line, how = r[t], "at in_date"
            centre = None
        else:
            before = sorted(tt for tt in r if t - six <= tt < t)
            if not before:
                continue
            t1 = before[-1]
            after = sorted(tt for tt in r if t < tt <= t + six)
            earlier = sorted(tt for tt in r if t1 - six <= tt < t1)
            if after:
                t2 = after[0]
                line, how = _vit_interp(r[t1], t1, r[t2], t2, t), \
                    f"interpolated from {t1:%Y%m%d%H} and {t2:%Y%m%d%H}"
                centre = _vit_center(r[t1], t1, r[t2], t2, t)
            elif earlier:
                t0 = earlier[-1]
                line, how = _vit_interp(r[t0], t0, r[t1], t1, t), \
                    f"extrapolated from {t0:%Y%m%d%H} and {t1:%Y%m%d%H}"
                centre = _vit_center(r[t0], t0, r[t1], t1, t)
            else:
                line, how = _vit_set(r[t1], {3: t.strftime("%Y%m%d"), 4: t.strftime("%H%M")}), \
                    f"persisted from {t1:%Y%m%d%H} (no other record within 6 h)"
                centre = None
        p = line.split()
        lat, lon = _vit_latlon(p)
        lat_t, lon_t = centre if centre else (lat, lon)
        storms.append(dict(id=sid, name=p[2], lat=lat, lon=lon, lat_t=lat_t, lon_t=lon_t, vmax=float(p[12]),
                           line=line, how=how))
    return storms
