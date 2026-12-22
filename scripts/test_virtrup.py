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

VD_ZtorAdj is also run with a third model of negligible weight, which makes HAZ
compute every rupture bin directly instead of from the table shared by the
sources (src/39_RupTab.f); the first two models' curves must agree.

VE_PolySingle: source type 10 (polygon with virtual ruptures) with one
epicentre and one rupture per source, Rrup computed here; VE2 is far enough
east of the site that the rupture's strike must be taken at the rupture.

VE_PolyEdges: type 10 with leaky edges, strict edges, one strict edge, and a
zone narrower than the rupture; the nearest rupture must stop at a strict edge
(or, cut, reach it exactly) and the rate must be unchanged.

VF_GridClip: grid cells clipped to the source's zone boundary (types 3 and 9),
against the same rates on finer cells inside the boundary; a boundary around
the whole grid changes nothing.

Strikes are geographic: the tests turn each into the site frame by the angle
between north at the rupture and the frame's y axis, as HAZ does.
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


def run_case(case, tmp_path, tables=False, cases=CASES):
    work = tmp_path / case
    shutil.copytree(os.path.join(cases, case, "Input"), work, symlinks=True)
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


def unproject(x, y):
    """Longitude and latitude of site-frame (x, y) km (inverse of project)."""
    d, b = math.hypot(x, y) / 6371.0, math.atan2(x, y)
    p1, l1 = math.radians(SITE[1]), math.radians(SITE[0])
    p2 = math.asin(math.sin(p1) * math.cos(d) + math.cos(p1) * math.sin(d) * math.cos(b))
    l2 = l1 + math.atan2(math.sin(b) * math.sin(d) * math.cos(p1), math.cos(d) - math.sin(p1) * math.sin(p2))
    return math.degrees(l2), math.degrees(p2)


def north_angle(lon, lat):
    """Angle (deg, clockwise) from the site frame's y axis to north at (lon, lat)."""
    x1, y1 = project(lon, lat)
    x2, y2 = project(lon, lat + 1e-3)
    return math.degrees(math.atan2(x2 - x1, y2 - y1))


def rupture_rrup(strike, dip, thick, zc, aspect, hdr=0.5, ztor=False, epi=None, mag=MAG,
                 area_a=-4.0, geographic=True):
    """Rrup (or, with ztor=True, the depth to the top) of the single rupture of
    a VB, VC, VD or VE source; hdr: hypocentre position down the width from the
    top; epi: the epicentre's longitude and latitude (type 10; default the VB
    cell's type-9 epicentre); area 10^(area_a + mag); geographic=False takes
    the strike at the site instead of at the rupture."""
    if epi is None:
        # Epicentre: the cell's one 1 km sub-cell, at the centre of its 1 km
        # distance bin and 10 deg azimuth sector (bothDir = 0: 36 sectors)
        gx, gy = project(*CELL)
        x, y = gx + 0.5, gy + 0.5
        r = int(math.hypot(x, y)) + 0.5
        az = math.radians((int((math.degrees(math.atan2(x, y)) % 360) / 10) + 0.5) * 10)
        ex, ey = r * math.sin(az), r * math.cos(az)
        epi = unproject(ex, ey)
    else:
        ex, ey = project(*epi)
    if geographic:
        strike = strike + north_angle(*epi)
    # Rupture size: constant aspect ratio, width capped at the thickness
    area = 10 ** (area_a + mag)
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
    s = np.linspace(-length / 2, length / 2, max(1501, int(length / 0.01)))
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


@pytest.mark.skipif(not os.path.isdir(TABLES), reason="set NGAEAST_TABLES to H.7.1_Median_Models")
def test_shared_table(tmp_path):
    """The probabilities shared by the sources (39_RupTab.f) against the direct
    calculation, which a third model of negligible weight brings back."""
    run_case("VD_ZtorAdj", tmp_path / "table", tables=True)
    src = tmp_path / "cases" / "VD_ZtorAdj"
    shutil.copytree(os.path.join(CASES, "VD_ZtorAdj"), src, symlinks=True)
    run = src / "Input" / "Run_VD_ZtorAdj.txt"
    lines = run.read_text().split("\n")
    i = next(k for k, v in enumerate(lines) if "Number of GM Models" in v)
    lines[i] = "3" + lines[i][1:]
    lines.insert(i + 3, "-102  0.0  0.0  1.0E-9  0.0  0  -1  0.503442     (AB06)")
    run.write_text("\n".join(lines))
    run_case("VD_ZtorAdj", tmp_path / "direct", tables=True, cases=str(tmp_path / "cases"))
    a, b = (read_out1(str(tmp_path / d / "VD_ZtorAdj" / "VD_ZtorAdj_Site1.out1")) for d in ("table", "direct"))
    assert len(b) == 3 * len(a) // 2
    diff = {k: np.max(np.abs(a[k] / b[k] - 1)) for k in a}
    # single ruptures (sources 1, 2) fall between nodes; the gridded ones average out
    assert max(v for k, v in diff.items() if k[0] <= 2) < 0.01, diff
    assert max(v for k, v in diff.items() if k[0] == 3) < 0.003, diff
    assert any(v > 0 for v in diff.values())  # the two ways were both used



@pytest.mark.skipif(not os.path.isdir(TABLES), reason="set NGAEAST_TABLES to H.7.1_Median_Models")
@pytest.mark.parametrize("direct", [False, True])
@pytest.mark.parametrize("vs30", [3000.0, 760.0])
def test_ztor_rs24(tmp_path, vs30, direct):
    """7601 is 7501 plus the Ramos-Sepulveda et al. (2024) adjustment (PGA: mu -0.040,
    b -0.346 for Vs30 above 1000 m/s, constant above 2000 m/s), the same as between 7301
    and 7001; from the shared table and, with a model it does not cover, directly."""
    src = tmp_path / "cases" / "VD_ZtorAdj"
    shutil.copytree(os.path.join(CASES, "VD_ZtorAdj"), src, symlinks=True)
    run = src / "Input" / "Run_VD_ZtorAdj.txt"
    lines = run.read_text().split("\n")
    i = next(k for k, v in enumerate(lines) if "Number of GM Models" in v)
    models = [7501, 7601] + ([7001, 7301] if direct else [])
    lines[i:i + 3] = [str(len(models))] + [f"-{j}  0.0  0.0  {1 / len(models)}  0.0  0  -1  0.6" for j in models]
    text = "\n".join(lines)
    assert text.count("  2000.0  ") == 1
    run.write_text(text.replace("  2000.0  ", f"  {vs30}  "))
    m = run_case("VD_ZtorAdj", tmp_path, tables=True, cases=str(tmp_path / "cases"))
    c = read_out1(str(tmp_path / "VD_ZtorAdj" / "VD_ZtorAdj_Site1.out1"))
    expect = -0.040 - (0.346 * np.log(2.0) if vs30 > 2000 else 0.0)
    for pair in ((1, 2), (3, 4))[:len(models) // 2]:
        for source in (1, 2):  # single ruptures
            mu1, mu2, s1, s2 = ln_medians(c[(source, pair[0])], c[(source, pair[1])], np.array(m["ampl"]), 0.6)
            assert s1 < 3e-3 and s2 < 3e-3
            assert abs((mu2 - mu1) - expect) < 2e-3, (pair, source, mu2 - mu1, expect)

def test_poly_single(tmp_path):
    m = run_case("VE_PolySingle", tmp_path)
    dmin = {f["name"].strip(): f["dist_min"] for f in m["faults"]}
    # one epicentre per source: the mean of the polygon's vertices
    epi1 = (SITE[0] + 0.121, SITE[1] + 0.041)
    epi2 = (SITE[0] + 3.001, SITE[1] + 0.501)
    expect = {
        "VE1": rupture_rrup(30, 90, 20, 10.0, 2.0, epi=epi1),
        "VE2": rupture_rrup(160, 90, 10, 5.0, 50.0, epi=epi2, mag=7.95, area_a=-4.4),
    }
    # the strike must be taken at the rupture for VE2
    assert abs(expect["VE2"] - rupture_rrup(160, 90, 10, 5.0, 50.0, epi=epi2, mag=7.95, area_a=-4.4,
                                            geographic=False)) > 1.0
    for name, d in expect.items():
        assert abs(dmin[name] - d) <= 0.05 + 0.002 * d, (name, dmin[name], d)


def seg_dist(p, a, b):
    """Distance from point p to the segment a-b (2-D)."""
    p, a, b = (np.asarray(v, float) for v in (p, a, b))
    t = np.clip((p - a) @ (b - a) / ((b - a) @ (b - a)), 0, 1)
    return float(np.hypot(*(a + t * (b - a) - p)))


def test_poly_edges(tmp_path):
    m = run_case("VE_PolyEdges", tmp_path)
    assert m["ampl"][0] == pytest.approx(1e-5)
    f = {x["name"].strip(): x for x in m["faults"]}
    # every rupture exceeds 1e-5 g: the hazard there is the rate (0.01)
    for name in ("VE3", "VE4", "VE5", "VE6", "VE7", "VE8", "VE9"):
        assert f[name]["rate"][0] == pytest.approx(0.01, rel=2e-4), name
    # zone from 20 km east of the site; E-W ruptures 29.7 km long, 2 km lattice;
    # out3 gives the nearest Rrup bin's mean (bins of 2%) to 0.1 km
    half, step = 891.25 / 30.0 / 2, 2.0
    tol = 0.1 + 0.02 * 20
    assert 20 - half - tol <= f["VE3"]["dist_min"] <= 20 - half + step + tol  # leaky: sticks out
    for name in ("VE4", "VE5"):                                               # strict west edge
        assert 20 - 0.1 <= f[name]["dist_min"] <= 20 + step + tol, name
    assert abs(f["VE6"]["dist_min"] - 20) <= tol                              # cut to the zone
    assert abs(f["VE9"]["dist_min"] - 20) <= tol                              # west end on the edge
    # VE8: the cut ruptures span the zone along strike, so the nearest is within
    # a lattice step of the zone's nearest point (none outside the zone)
    sys_path = os.path.join(CASES, "VE_PolyEdges", "Input", "Source_VE_PolyEdges.txt")
    with open(sys_path) as fh:
        txt = fh.read().split("\nVE8\n")[2].split("\n")
    nv = int(txt[3].split()[0])
    poly = [project(*map(float, txt[4 + k].split()[:2])) for k in range(nv)]
    d_zone = min(seg_dist((0.0, 0.0), poly[k], poly[k + 1]) for k in range(nv - 1))
    assert d_zone - 0.1 <= f["VE8"]["dist_min"] <= d_zone + step + 0.1 + 0.02 * d_zone, (f["VE8"]["dist_min"], d_zone)
    # strict edges move rate away from the site
    assert f["VE4"]["rate"][-1] < f["VE3"]["rate"][-1]


def test_grid_clip(tmp_path):
    m = run_case("VF_GridClip", tmp_path)
    r = {f["name"].strip(): np.array(f["rate"]) for f in m["faults"]}
    dmin = {f["name"].strip(): f["dist_min"] for f in m["faults"]}
    # every rupture exceeds the first level: the rate (0.01) is unchanged
    assert m["ampl"][0] == pytest.approx(1e-5)
    for name, v in r.items():
        assert v[0] == pytest.approx(0.01, rel=1e-3), name
    # clipped cells against the same rates on finer cells, points and ruptures
    for a, b in (("VF1", "VF2"), ("VF3", "VF4")):
        ratio = r[a] / r[b]
        assert np.all(np.abs(ratio - 1) < 0.01), (a, ratio)
    # clipping matters: the whole cells reach closer to the site
    assert r["VF6"][-1] > 1.05 * r["VF3"][-1]
    # a boundary around the grid leaves it as it is
    assert np.array_equal(r["VF5"], r["VF6"])
    # triangle: nearest point (epicentral; the shallowest depth is within 1 km)
    lon0, lat0 = SITE[0] + 0.1, SITE[1] - 0.2
    tri = [project(lon0 + a, lat0 + b) for a, b in ((0.38, 0.01), (0.38, 0.39), (0.02, 0.39))]
    d = min(seg_dist((0.0, 0.0), tri[k], tri[(k + 1) % 3]) for k in range(3))
    assert d - 1.0 <= dmin["VF7"] <= d + 2.0, (dmin["VF7"], d)


def test_grid_clip_wrong_zone(tmp_path):
    """A polygon that leaves whole cells outside stops the run."""
    work = tmp_path / "wrong"
    shutil.copytree(os.path.join(CASES, "VF_GridClip", "Input"), work)
    grid = work / "grid_box.dat"
    head = grid.read_text().split("CLIP")[0]
    lon, lat = SITE[0] + 2, SITE[1] + 2
    grid.write_text(head + f"CLIP 3\n{lon} {lat}\n{lon + 1} {lat}\n{lon} {lat + 1}\n")
    out = subprocess.run([os.path.abspath(HAZ_BIN)], input="0\n0\nRun_VF_GridClip.txt\n", text=True,
                         cwd=work, capture_output=True)
    assert out.returncode != 0 and "cell outside the CLIP polygon" in out.stdout
