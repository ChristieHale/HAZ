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

VC_Hdr: as VB, with the hypocentre off the rupture centre (HDR).

VD_ZtorAdj: the NGA-East ZTOR adjustment (model 7501 against 7001, with ZTOR
bins). For each single rupture the ln-median difference is recovered from the
two out1 curves (fixed sigma) and compared with Eqs. 13-4 to 13-7; for the
gridded source the ZTOR bins must leave the plain-median hazard unchanged.
Needs the NGA-East median tables: NGAEAST_TABLES, or the RTest11 link
tests/reference/RTest11/Input/H.7.1_Median_Models; skipped otherwise.
"""

import math
import os
import shutil
import subprocess
from statistics import NormalDist

import numpy as np
import pytest

import io_tools

HERE = os.path.dirname(os.path.abspath(__file__))
CASES = os.path.join(HERE, "..", "tests", "virtrup")

HAZ_BIN = os.environ.get("HAZ_BIN", os.path.join(HERE, "..", "build", "HAZ"))
pytestmark = pytest.mark.skipif(not os.path.isfile(HAZ_BIN), reason="set HAZ_BIN to the HAZ executable")

TABLES = os.environ.get("NGAEAST_TABLES", os.path.join(HERE, "..", "tests", "reference", "RTest11",
                                                      "Input", "H.7.1_Median_Models"))

SITE = (-90.00, 35.00)
CELL = (-90.00 + 0.12, 35.00 + 0.04)  # SW corner of the single VB grid cell
MAG = 6.05


def run_case(case, tmp_path, tables=False):
    work = tmp_path / case
    shutil.copytree(os.path.join(CASES, case, "Input"), work, symlinks=True)
    if tables:
        link = work / "H.7.1_Median_Models"
        if os.path.lexists(link):
            os.remove(link)
        os.symlink(os.path.realpath(TABLES), link)
    out = subprocess.run([os.path.abspath(HAZ_BIN)], input=f"0\n0\nRun_{case}.txt\n", text=True,
                         cwd=work, capture_output=True)
    assert "Normal termination" in out.stdout, out.stdout[-2000:]
    return io_tools.read_out3(str(work / f"{case}_Site1.out3"))["models"][0]


def read_out1(path):
    """{(source, GMM): hazard curve} from an out1 file (one width branch and
    one parameter set per source, as in the VD sources)."""
    curves = {}
    with open(path) as f:
        next(f)
        while True:
            h = f.readline()
            if not h.strip():
                break
            iflt, iw, ip, natt, nwid, nft, npar, nint = (int(x) for x in h.split())
            for ia in range(natt):
                for _ in range(nft * npar):
                    v = np.array(f.readline().split(), float)
                    curves[(iflt, ia + 1)] = curves.get((iflt, ia + 1), 0) + v
    return curves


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


def rupture_rrup(strike, dip, thick, zc, aspect, hdr=0.5, ztor=False):
    """Rrup (or, with ztor=True, the depth to the top) of the single rupture of
    a VB, VC or VD source; hdr: hypocentre position down the width from the top."""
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
    # Rectangle with the hypocentre hdr widths below its top edge, moved down
    # dip to keep it inside [0, thick]
    st, dp = math.radians(strike), math.radians(dip)
    u = np.array([math.sin(st), math.cos(st), 0.0])
    v = np.array([math.cos(st) * math.cos(dp), -math.sin(st) * math.cos(dp), math.sin(dp)])
    c = np.array([ex, ey, zc]) + (0.5 - hdr) * w * v
    top, bot = c[2] - w / 2 * math.sin(dp), c[2] + w / 2 * math.sin(dp)
    if top < 0:
        c = c + (-top / math.sin(dp)) * v
    elif bot > thick:
        c = c - ((bot - thick) / math.sin(dp)) * v
    if ztor:
        return float(c[2] - w / 2 * math.sin(dp))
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


def test_hdr(tmp_path):
    m = run_case("VC_Hdr", tmp_path)
    dmin = {f["name"].strip(): f["dist_min"] for f in m["faults"]}
    expect = {
        "VC1": rupture_rrup(300, 45, 20, 10.0, 2.0, hdr=0.666667),
        "VC2": rupture_rrup(200, 60, 20, 5.0, 10 ** (-4.0 + MAG) / 15.0 ** 2, hdr=0.9),
    }
    # the off-centre hypocentre must make a difference here
    assert abs(expect["VC1"] - rupture_rrup(300, 45, 20, 10.0, 2.0)) > 0.5
    for name, d in expect.items():
        assert abs(dmin[name] - d) <= 0.05 + 0.002 * d, (name, dmin[name], d)


def ztor_adj_pga(m, ztor):
    """NGA-East Eqs. 13-4 to 13-7 at PGA (Table 13-3: b1 0.05346, b2 -0.01457)."""
    b1, b2 = 0.05346, -0.01457
    fm = b1 if m <= 5 else b1 + b2 * (m - 5) / 1.5 if m <= 6.5 else b1 + b2
    e = float(np.interp(m, [4, 4.5, 5, 5.5, 6, 6.5, 7, 7.5, 8, 8.2],
                        [10, 10, 8.9, 8.0, 6.7, 4.3, 2.0, 0, 0, 0]))
    if ztor < e - 2:
        dz = ztor - (e - 2)
    elif ztor > e + 2:
        dz = max(min(10.0, ztor) - (e + 2), 0.0)
    else:
        dz = 0.0
    return fm * dz


def ln_medians(curve1, curve2, ampl, sigma):
    """Mean ln medians of two single-rupture hazard curves with the same rate
    nu and fixed sigma, H = nu Q((ln a - mu)/sigma); nu is the value that makes
    the first curve's ln median the same at every amplitude."""
    q = NormalDist()
    ln_a = np.log(ampl)

    def mus(curve, nu):
        ok = (curve > 1e-10 * nu) & (curve < 0.999 * nu)
        return ln_a[ok] - sigma * np.array([q.inv_cdf(1 - h / nu) for h in curve[ok]])

    lo, hi = curve1.max() * 1.000001, curve1.max() * 10
    for _ in range(200):  # golden-section search on the spread of mu
        a, b = lo + 0.382 * (hi - lo), lo + 0.618 * (hi - lo)
        if np.std(mus(curve1, a)) < np.std(mus(curve1, b)):
            hi = b
        else:
            lo = a
    nu = (lo + hi) / 2
    m1, m2 = mus(curve1, nu), mus(curve2, nu)
    return m1.mean(), m2.mean(), np.std(m1), np.std(m2)


@pytest.mark.skipif(not os.path.isdir(TABLES), reason="set NGAEAST_TABLES to H.7.1_Median_Models")
def test_ztor_adjustment(tmp_path):
    m = run_case("VD_ZtorAdj", tmp_path, tables=True)
    ampl = np.array(m["ampl"])
    c = read_out1(str(tmp_path / "VD_ZtorAdj" / "VD_ZtorAdj_Site1.out1"))
    ztors = {1: rupture_rrup(200, 60, 20, 5.0, 10 ** (-4.0 + MAG) / 15.0 ** 2, ztor=True),
             2: rupture_rrup(120, 45, 20, 10.0, 2.0, hdr=0.1, ztor=True)}
    assert abs(ztors[1]) < 1e-6 and 9.0 < ztors[2] < 10.0
    for src, ztor in ztors.items():
        mu1, mu2, s1, s2 = ln_medians(c[(src, 1)], c[(src, 2)], ampl, 0.6)
        assert s1 < 2e-3 and s2 < 2e-3, (src, s1, s2)  # one rupture: a single median
        expect = ztor_adj_pga(MAG, ztor)
        assert abs(expect) > 0.04
        assert abs((mu2 - mu1) - expect) < 2e-3, (src, mu2 - mu1, expect)
    # ZTOR bins alone do not change the plain-median hazard of the gridded source
    r = c[(3, 1)] / c[(4, 1)]
    assert np.all(np.abs(r - 1) < 0.005), r
