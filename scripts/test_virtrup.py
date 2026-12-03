"""Tests of source type 9: gridded seismicity with virtual finite ruptures.

These run the HAZ executable on the inputs in tests/virtrup (written by
tests/virtrup/make_inputs.py). Set HAZ_BIN to the executable; the tests are
skipped when it cannot be found. Run with pytest from scripts/.

VA_PointLimit: type 9 with very small ruptures against type 3 point sources
(psCorFlag = 0). Both put each earthquake at the same distance-bin centre and
depth, so they differ only by the Rrup binning.

VB_SingleRupture: each type-9 source has exactly one rupture. Its Rrup (the
minimum Rrup in out3) is computed here independently, by sampling the
rectangle densely.
"""

import math
import os
import shutil
import subprocess

import numpy as np
import pytest

import io_tools

HERE = os.path.dirname(os.path.abspath(__file__))
CASES = os.path.join(HERE, "..", "tests", "virtrup")

HAZ_BIN = os.environ.get("HAZ_BIN", os.path.join(HERE, "..", "build", "HAZ"))
pytestmark = pytest.mark.skipif(not os.path.isfile(HAZ_BIN), reason="set HAZ_BIN to the HAZ executable")

SITE = (-90.00, 35.00)
CELL = (-90.00 + 0.12, 35.00 + 0.04)  # SW corner of the single VB grid cell
MAG = 6.05


def run_case(case, tmp_path):
    work = tmp_path / case
    shutil.copytree(os.path.join(CASES, case, "Input"), work)
    out = subprocess.run([os.path.abspath(HAZ_BIN)], input=f"0\n0\nRun_{case}.txt\n", text=True,
                         cwd=work, capture_output=True)
    assert "Normal termination" in out.stdout, out.stdout[-2000:]
    return io_tools.read_out3(str(work / f"{case}_Site1.out3"))["models"][0]


def test_point_limit(tmp_path):
    m = run_case("VA_PointLimit", tmp_path)
    rates = {f["name"].strip(): np.array(f["rate"]) for f in m["faults"]}
    ratio = rates["VA_type9"] / rates["VA_type3"]
    assert np.all(np.abs(ratio - 1) < 0.01), ratio


def project(lon, lat):
    """Site-centred x (east), y (north) in km, as S20_ConvertCoordinates2."""
    p1, p2 = math.radians(SITE[1]), math.radians(lat)
    dl = math.radians(lon - SITE[0])
    a = math.sin((p2 - p1) / 2) ** 2 + math.cos(p1) * math.cos(p2) * math.sin(dl / 2) ** 2
    d = 6371.0 * 2 * math.atan2(math.sqrt(a), math.sqrt(1 - a))
    b = math.atan2(math.sin(dl) * math.cos(p2), math.cos(p1) * math.sin(p2) - math.sin(p1) * math.cos(p2) * math.cos(dl))
    return d * math.sin(b), d * math.cos(b)


def rupture_rrup(strike, dip, thick, zc, aspect):
    """Rrup of the single rupture of a VB source."""
    # Epicentre: the cell's one 1 km sub-cell, at the centre of its 1 km
    # distance bin and 10 deg azimuth sector (bothDir = 0: 36 sectors)
    gx, gy = project(*CELL)
    x, y = gx + 0.5, gy + 0.5
    r = int(math.hypot(x, y)) + 0.5
    az = math.radians((int((math.degrees(math.atan2(x, y)) % 360) / 10) + 0.5) * 10)
    ex, ey = r * math.sin(az), r * math.cos(az)
    # Rupture size: area 10^(-4 + M), constant aspect ratio, width capped at the thickness
    area = 10 ** (-4.0 + MAG)
    w = min(math.sqrt(area / aspect), thick / math.sin(math.radians(dip)))
    length = area / w
    # Rectangle centred on the hypocentre, moved down dip to keep it inside [0, thick]
    st, dp = math.radians(strike), math.radians(dip)
    u = np.array([math.sin(st), math.cos(st), 0.0])
    v = np.array([math.cos(st) * math.cos(dp), -math.sin(st) * math.cos(dp), math.sin(dp)])
    c = np.array([ex, ey, zc])
    top, bot = zc - w / 2 * math.sin(dp), zc + w / 2 * math.sin(dp)
    if top < 0:
        c = c + (-top / math.sin(dp)) * v
    elif bot > thick:
        c = c - ((bot - thick) / math.sin(dp)) * v
    s = np.linspace(-length / 2, length / 2, 1501)
    t = np.linspace(-w / 2, w / 2, 1501)
    pts = c[None, None, :] + s[:, None, None] * u + t[None, :, None] * v
    return float(np.sqrt((pts ** 2).sum(-1)).min())


def test_single_rupture(tmp_path):
    m = run_case("VB_SingleRupture", tmp_path)
    dmin = {f["name"].strip(): f["dist_min"] for f in m["faults"]}
    expect = {
        "VB1": rupture_rrup(30, 90, 20, 10.0, 2.0),
        "VB2": rupture_rrup(120, 45, 20, 10.0, 2.0),
        "VB3": rupture_rrup(200, 60, 20, 5.0, 10 ** (-4.0 + MAG) / 15.0 ** 2),
        "VB4": rupture_rrup(75, 90, 6, 3.0, 0.5),
    }
    for name, d in expect.items():
        # out3 gives the minimum distance to 0.1 km
        assert abs(dmin[name] - d) <= 0.05 + 0.002 * d, (name, dmin[name], d)
