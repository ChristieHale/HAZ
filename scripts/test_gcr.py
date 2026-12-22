"""Tests of the NGA-East Gulf Coast (GCR) adjustment (src/38_GulfCoast.f).

These run the HAZ executable on tests/gcr/GA_Regions (written by
tests/gcr/make_inputs.py): one source of each type the adjustment covers, and
two made-up regions. Set HAZ_BIN to the executable; the tests are skipped when
it cannot be found. Run with pytest from scripts/.

The path lengths and ln shifts are worked out here independently, by stepping
along the straight path from the site. For each source, HAZ is then run without
the adjustment and with the four branches (PEER/DASG x Large/Small) written out
as four weighted GMMs with those constant shifts; the source's mean hazard must
be the same as with the adjustment on.
"""

import csv
import filecmp
import math
import os
import re
import shutil
import subprocess

import numpy as np
import pytest

import io_tools

HERE = os.path.dirname(os.path.abspath(__file__))
CASE = "GA_Regions"
INPUT = os.path.join(HERE, "..", "tests", "gcr", CASE, "Input")
HAZ_BIN = os.environ.get("HAZ_BIN", os.path.join(HERE, "..", "build", "HAZ"))
pytestmark = pytest.mark.skipif(not os.path.isfile(HAZ_BIN), reason="set HAZ_BIN to the HAZ executable")

SITE = (-90.0, 35.0)
PERIODS = [0.0, 0.2, 1.0]
R_EARTH = 6371.0
WT = {("PEER", "Large"): 0.67 * 0.6, ("PEER", "Small"): 0.67 * 0.4,
      ("DASG", "Large"): 0.33 * 0.6, ("DASG", "Small"): 0.33 * 0.4}
FAULT = [(-90.6, 39.0), (-90.0, 39.3), (-89.4, 39.9)]
MEMBER = [(-90.0, 39.0), (-89.6, 39.4)]
ZONE = [(-90.5, 38.5), (-89.5, 38.5), (-89.5, 39.0), (-90.5, 39.0), (-90.5, 38.5)]
CELL = [(-89.9, 39.0), (-89.89, 39.0), (-89.89, 39.01), (-89.9, 39.01), (-89.9, 39.0)]


def polygon(name):
    with open(os.path.join(INPUT, "regions", f"NGAE_GCR_{name}.csv")) as f:
        return [(float(r["Lon"]), float(r["Lat"])) for r in csv.DictReader(f)]


def inside(poly, lon, lat):
    c = np.zeros(lon.shape, bool)
    for (x1, y1), (x2, y2) in zip(poly, poly[1:] + poly[:1]):
        if y1 != y2:
            c ^= ((y1 > lat) != (y2 > lat)) & (lon < (x2 - x1) * (lat - y1) / (y2 - y1) + x1)
    return c


def to_xy(lon, lat):
    """Azimuthal equidistant projection about the site (km)."""
    a, b, d = math.radians(SITE[1]), math.radians(lat), math.radians(lon - SITE[0])
    h = math.sin((b - a) / 2) ** 2 + math.cos(a) * math.cos(b) * math.sin(d / 2) ** 2
    r = 2 * R_EARTH * math.asin(math.sqrt(h))
    az = math.atan2(math.sin(d) * math.cos(b), math.cos(a) * math.sin(b) - math.sin(a) * math.cos(b) * math.cos(d))
    return np.array([r * math.sin(az), r * math.cos(az)])


def path_lengths(target, n=200000):
    """Distance to the first crossing and the length of all pieces inside each
    region, along the great circle from the site to target (x, y km)."""
    r, az = math.hypot(*target), math.atan2(*target)
    d = (np.arange(n) + 0.5) / n * r / R_EARTH
    a = math.radians(SITE[1])
    lat = np.arcsin(math.sin(a) * np.cos(d) + math.cos(a) * np.sin(d) * math.cos(az))
    lon = SITE[0] + np.degrees(np.arctan2(math.sin(az) * np.sin(d) * math.cos(a),
                                          np.cos(d) - math.sin(a) * np.sin(lat)))
    out = {}
    for name in ("Large", "Small"):
        c = inside(polygon(name), lon, np.degrees(lat))
        out[name] = (r if c.all() else np.argmin(c) / n * r, c.mean() * r)
    return out


def closest(points):
    best = None
    q = [to_xy(*p) for p in points]
    for a, b in zip(q, q[1:]):
        u = b - a
        c = a + np.clip(-(a @ u) / (u @ u), 0, 1) * u
        if best is None or math.hypot(*c) < math.hypot(*best):
            best = c
    return best


def gamma(period):
    with open(os.path.join(INPUT, "regions", "DASG_GCR_Adjustment.csv")) as f:
        t = {r["Frequency"]: float(r["gamma"]) for r in csv.DictReader(f)}
    if period == 0:
        return t["PGA"]
    fr = sorted((float(k), v) for k, v in t.items() if k[0] != "P")
    return float(np.interp(math.log(1 / period), [math.log(a) for a, _ in fr], [b for _, b in fr]))


def branches(points, which, period):
    """[(weight, ln shift)]; which: 0 = first crossing, 1 = all pieces."""
    r = path_lengths(closest(points))
    return [(w, -0.00221 * max(0.0, r[reg][which] - 100) if model == "PEER" else gamma(period) * r[reg][which])
            for (model, reg), w in WT.items()]


def run(tmp_path, tag, edit):
    work = tmp_path / tag
    shutil.copytree(INPUT, work)
    f = work / f"Run_{CASE}.txt"
    f.write_text(edit(f.read_text()))
    out = subprocess.run([os.path.abspath(HAZ_BIN)], input=f"0\n0\nRun_{CASE}.txt\n", text=True, cwd=work,
                         capture_output=True)
    assert "Normal termination" in out.stdout, out.stdout[-2000:]
    return work


def rates(work, prefix):
    """Hazard by period of the sources whose names start with prefix, summed."""
    ms = io_tools.read_out3(str(work / f"{CASE}_Site1.out3"))["models"]
    return [sum(np.array(f["rate"]) for f in m["faults"] if re.match(prefix + r"(_\d)?$", f["name"].strip()))
            for m in ms]


def gcr(mode, zone_path):
    return lambda t: re.sub(r"^GCR .*$", f"GCR  {mode}  1  {zone_path}", t, flags=re.M)


def no_gcr(text):
    text, n = re.subn(r"^GCR .*\n.*\n", "", text, flags=re.M)
    assert n == 1
    return text


def tree(points, which):
    """The run without the adjustment, its GMM written out as four branches."""
    def edit(text):
        periods = iter(PERIODS)

        def gmms(m):
            rows = [f"-102  {d:.7f}  0.0  {w:.5f}  0.0  0  -1  0.503442"
                    for w, d in branches(points, which, next(periods))]
            return "4   Number of GM Models for Atten Type 1\n" + "\n".join(rows) + "\n"
        text, n = re.subn(r"^1 +Number of GM Models.*\n-102.*\n", gmms, no_gcr(text), flags=re.M)
        assert n == len(PERIODS)
        return text
    return edit


def compare(a, b, tol, floor=1e-9):
    for x, y in zip(a, b):
        use = y > floor
        assert use.sum() >= 4
        np.testing.assert_allclose(x[use], y[use], rtol=tol)


def test_paths_differ():
    """The case tells the two path definitions apart."""
    r = path_lengths(closest(FAULT))
    assert 100 < r["Large"][0] < r["Large"][1] - 100
    assert 50 < r["Small"][0] < 100


@pytest.mark.parametrize("name, points", [("GA_T1", FAULT), ("GA_T2", ZONE), ("GA_T8", MEMBER), ("GA_T10", ZONE)])
def test_rlme(tmp_path, name, points):
    """Types 1, 2, 8 and 10: one path from the closest point, first crossing."""
    new = rates(run(tmp_path, "gcr", gcr(2, 2)), name)
    compare(new, rates(run(tmp_path, "tree", tree(points, 0)), name), 0.005)


@pytest.mark.parametrize("zone_path", [1, 2])
def test_gridded(tmp_path, zone_path):
    """Type 9: the path of the cell's closest point, both definitions. Mode 3
    keeps the four branches; mode 2 puts their spread in the variance, which
    is approximate in the tail."""
    ref = rates(run(tmp_path, "tree", tree(CELL, zone_path - 1)), "GA_T9")
    compare(rates(run(tmp_path, "mode3", gcr(3, zone_path)), "GA_T9"), ref, 0.01)
    # the source's rate is 0.01: exceedance probability above 0.01, and 1e-4
    mode2 = rates(run(tmp_path, "mode2", gcr(2, zone_path)), "GA_T9")
    compare(mode2, ref, 0.02, floor=1e-4)
    compare(mode2, ref, 0.10, floor=1e-6)


def test_site_outside(tmp_path):
    """A site outside both regions: every output file is the same as without
    the adjustment, although paths cross a region."""
    def away(text):
        text, n = re.subn(r"^-90.000  35.000", "-94.000  35.000", text, flags=re.M)
        assert n == 1
        return text
    a = run(tmp_path, "gcr", away)
    b = run(tmp_path, "none", lambda t: no_gcr(away(t)))
    names = [f"{CASE}_Site1.out{i}" for i in range(1, 8)]
    assert filecmp.cmpfiles(a, b, names, shallow=False) == (names, [], [])
