"""Write the source type 9 (virtual ruptures) test inputs in tests/virtrup.

VA_PointLimit
    The same gridded source twice, as source type 3 (psCorFlag = 0, point
    sources) and as source type 9 with very small ruptures. Type 9 then puts
    every earthquake at the same distance bin and depth as type 3, so the two
    hazard curves differ only by the Rrup binning (about 1%).

VB_SingleRupture
    Type-9 sources on a grid with a single, tiny cell (one sub-source), one
    magnitude, one rupture size, one hypocentre depth and one strike
    (bothDir = 0): each source has exactly one rupture, so the mean Rrup in
    out3 is that rupture's Rrup. scripts/test_virtrup.py computes it
    independently. The sources cover vertical and dipping ruptures, a width
    capped at the zone thickness and a rupture moved down to stay below the
    top of the zone.

VC_Hdr
    As VB, with the hypocentre off the rupture centre (HDR, the optional third
    value on the strike line): HDR 2/3 with the rupture inside the zone, and
    HDR 0.9 with the rupture moved down to keep its top at the surface.

VD_ZtorAdj
    The NGA-East ZTOR adjustment (models 7501-7517) against the plain NGA-East
    medians (7001-7017), with ZTOR bins of 1 km (the optional fourth value on
    the strike line): a shallow (ZTOR 0) and a deep (ZTOR 9.5 km) single
    rupture, for which scripts/test_virtrup.py recovers the ln-median
    difference from out1 and checks it against Eqs. 13-4 to 13-7; and the VA
    grid with and without ZTOR bins, which must give the same hazard for the
    plain medians. Needs the NGA-East median tables (H.7.1_Median_Models) in
    the Input folder, as RTest11 does.

VE_PolySingle
    Source type 10 (polygon with virtual ruptures) with a polygon smaller than
    the lattice step, so it has one epicentre (the mean of its vertices), one
    magnitude, one rupture size, one hypocentre depth and one strike: each
    source has exactly one rupture, whose Rrup scripts/test_virtrup.py
    computes independently. VE1 is near the site; VE2 is 3 deg of longitude
    east of it, with a long rupture placed so that its Rrup depends on the
    strike being geographic (north at the rupture, not at the site).

VE_PolyEdges
    Type 10 on a rectangle 20 km east of the site, E-W ruptures of 30 km:
    with leaky edges (VE3) the nearest ruptures stick out of the zone towards
    the site; with strict edges (VE4) and with only the west edge strict (VE5)
    they stop at the west edge; with the zone narrower than the rupture (VE6,
    all edges strict) no rupture fits and they are cut to the zone. VE7 is the
    same zone as type 2 (point sources, psCorFlag = 0). The ground-motion
    levels start at 1e-5 g, which every rupture exceeds, so the hazard there
    is the source's rate: the strict edges must not change it.

VF_GridClip
    Grid cells cut by the source's zone boundary (the CLIP block of the grid
    file), types 3 and 9: a 0.1 deg grid clipped to a rectangle that halves its
    outer cells (VF1, VF3) against the same rates on 0.05 deg cells inside the
    rectangle (VF2, VF4); a boundary around the whole grid (VF5) against none
    (VF6); and a triangle (VF7), whose nearest point to the site gives the
    minimum distance.

Usage (from the repository root): python tests/virtrup/make_inputs.py tests/virtrup
"""
import os
import sys

ROOT = sys.argv[1]  # tests/virtrup

SITE = (-90.00, 35.00)

RUN = """{source}
45.4                        version of fault file
30.0  40.0  -95.0  -85.0     min max lat long (grid sources only)
1000.  1000.                 maxdist (types 1 and 2)
{title}
1  1                        nProb, nAttenType
0.0  8  0  0                 period, max epsilon, dir flag, pcflag
{levels}
{gmms}
0                           psCorFlag
3                           Number of deag mag values
5  6  7
4                           Number of deag dist values
0  10  50  1000
4                           Number of deag eps values
-10.  0.  1.  10.
4                           Number of deag dir values
0.0  0.10  0.40  2.0
0                           soil amp
1                           nSites
{lon:.3f}  {lat:.3f}  2000.0  0.0  0.0  0.0  0.8  0   site (lon, lat, Vs30, Z1.0, Z1.5, Z2.5, Vrup, FABA)
""" + "\n".join("{case}_Site1.out%d" % i for i in range(1, 8)) + "\n"

GMM_AB06 = """1                           Number of GM Models for Atten Type 1
-102  0.0  0.0  1.0  0.0  0  -1  0.503442     jcalc, const1, const2, wt, SigVaradd, mixflag, j_sigma, fix_sigma (AB06 hard rock, fixed sigma)"""

GMM_ZTOR = """2                           Number of GM Models for Atten Type 1
-7001  0.0  0.0  0.5  0.0  0  -1  0.6     jcalc, const1, const2, wt, SigVaradd, mixflag, j_sigma, fix_sigma (NGA-East model 1, fixed sigma)
-7501  0.0  0.0  0.5  0.0  0  -1  0.6     (NGA-East model 1 with the ZTOR adjustment, fixed sigma)"""

LEVELS = """8
0.01  0.03  0.05  0.1  0.2  0.3  0.5  1"""

SYSTEM = """{name}
1.0                         Prob Activity
1                           Number of seg models
1.0                           wts for seg models
1                           Number of segments
1                             flags for seg model
"""


def source_block(name, stype, grid, dip, strikes, both, thick, mmin, mmax, hx, hz,
                 area, width, depth_model="0  0.0  0.0  0.0", extra="", poly=None, edges=None,
                 step=1.0):
    """One gridded source (type 3 or 9), or with poly (a list of lon, lat
    vertices) a polygon source (type 2 or 10), with an exponential magnitude
    pdf. extra: optional type-9/10 values after bothDir (HDR, dZtor); edges:
    the type-10 edge-flag line; step: the sample step (type 10: the lattice
    spacing)."""
    both = f"{both}  {extra}" if extra else f"{both}"
    lines = [SYSTEM.format(name=name).rstrip("\n"), name,
             f"{stype}  1  1  {format(step, '.2f' if step < 0.1 else '.1f')}  0  0          source type, max dist type, atten type, sample step, dirflag, synflag",
             "1.0                         aleatory seg wt",
             f"{dip:g}  0.0                  dip, depth to top"]
    if poly is None:
        lines.append(grid)
    else:
        lines.append(f"{len(poly)}                           number of vertices")
        lines += [f"{lon:.4f}  {lat:.4f}" for lon, lat in poly]
    if stype in (9, 10):
        if isinstance(strikes, int):
            lines.append(f"{strikes}  {both}                      nStrike (negative: evenly spaced), both dip directions")
        else:
            ax, wt = strikes
            lines += [f"{len(ax)}  {both}                      nStrike, both dip directions",
                      "  ".join(f"{a:g}" for a in ax) + "                strikes",
                      "  ".join(f"{w:g}" for w in wt) + "                strike weights"]
    if stype == 10:
        lines.append(f"{edges}                     edge flags (1 strict, 0 leaky)")
    lines += ["1                           Number of dip variations",
              "0.0                           dip variations",
              "1.0                           wt for dip variations",
              "1                           Number of b-values",
              "1.0                           b-values",
              "1.0                           wts for b-values",
              "1                           Number of activity rates",
              "1.0  0.01  1.0                b-value, act rate, wt",
              "0.0 1.0 0.0 0.0             wts for SR, AR, RI, MoRate branches",
              "0                           Number of slip rates",
              "0                           Number of rec int",
              "0                           Number of moment rates",
              "1                           Number of mag recur models",
              "1                             mag recur model (1 = exp)",
              "1.0                           wts for mag recur model",
              "0.0 0.0 0.0                   mpdf1, mpdf2, mpdf3",
              "1                           Number of crustal thicknesses",
              f"{thick:g}                          crustal thicknesses",
              "1.0                           wts for crustal thicknesses",
              f"{depth_model}            Depth pdf model and param",
              "1                           Number of Max Magnitudes",
              f"{mmax:g}                           Mmax",
              "1.0                           Mmax weights",
              f"{mmin:g}  0.1  {hx:g}  {hz:g}  1  1  0.0     magmin, magstep, hxStep, hzStep, nRupArea, nRupWidth, depthMin",
              f"{area[0]:g}  {area[1]:g}  0.0           rupArea coeff: a, b, sigma (log10)",
              f"{width[0]:g}  {width[1]:g}  {width[2]:g}  0.0     rupWidth coeff",
              "1                           Number of fault mech models",
              "1.0                           wts for fault mech models",
              "1                           Number of fault mech",
              "0.0                           fault mech",
              "1.0                           wts for fault mech"]
    return "\n".join(lines) + "\n"


def grid_file(path, lon0, lat0, nx, ny, d, rate):
    rows = [f"{lon0 + i * d:10.4f}{lat0 + j * d:10.4f}{rate:12.4e}" for i in range(nx) for j in range(ny)]
    write_grid(path, rows, d)


def write_grid(path, rows, d, clip=None):
    """Grid file from its cell lines; clip: the zone boundary (lon, lat vertices)."""
    with open(path, "w") as f:
        f.write("    1\ntest grid (lon, lat of the SW corner of each cell, rate)\n")
        f.write(f"{len(rows)}  {d:g}  {d:g}\n" + "\n".join(rows) + "\n")
        if clip:
            f.write(f"CLIP  {len(clip)}\n" + "".join(f"{x:10.4f}{y:10.4f}\n" for x, y in clip))


def write_case(case, title, blocks, grids, gmms=GMM_AB06, levels=LEVELS):
    d = os.path.join(ROOT, case, "Input")
    os.makedirs(d, exist_ok=True)
    for fn, args in grids.items():
        grid_file(os.path.join(d, fn), *args)
    src = f"Source_{case}.txt"
    with open(os.path.join(d, src), "w") as f:
        f.write("1                          iCoor (0=x,y 1=long,lat)\n")
        f.write(f"{len(blocks)}                          Number of fault systems\n")
        f.write("".join(blocks))
    with open(os.path.join(d, f"Run_{case}.txt"), "w") as f:
        f.write(RUN.format(source=src, title=title, lon=SITE[0], lat=SITE[1], case=case, gmms=gmms,
                           levels=levels))


# VA: 1 x 1 deg block (10 x 10 cells of 0.1 deg) around the site, M 5.0-6.5,
# variable horizontal and depth steps; type 9 ruptures are about 3 m long.
STR5 = ([130, 0, 35, 60, 90], [0.2, 0.2, 0.4, 0.1, 0.1])
VA = [source_block("VA_type3", 3, "grid_block.dat", 90, None, 1, 15, 5.0, 6.5, -999, -999,
                   (-10.0, 1.0), (-777, -4.254, 0.785)),
      source_block("VA_type9", 9, "grid_block.dat", 90, STR5, 1, 15, 5.0, 6.5, -999, -999,
                   (-10.0, 1.0), (-777, -4.254, 0.785))]
write_case("VA_PointLimit", "Type 9 with tiny ruptures against type 3 point sources", VA,
           {"grid_block.dat": (SITE[0] - 0.5, SITE[1] - 0.5, 10, 10, 0.1, 1.0)})

# VB: one 0.0001 deg cell about 11 km east-north-east of the site; M 6.0-6.1
# (one magnitude, 6.05); fixed 1 km horizontal steps; area 10^(-4 + M) km^2.
# Source (strike, dip, thickness, hzStep, aspect ratio L/W, depth model):
#   VB1  vertical, strike 30, T 20, one depth (10 km), L/W 2
#   VB2  dip 45, strike 120, T 20, one depth (10 km), L/W 2
#   VB3  dip 60, strike 200, T 20, depths 5 and 15 km with the triangle depth
#        model putting all the weight on 5 km; W = 15 km, so the rupture is
#        moved down 1.5 km to keep its top at 0
#   VB4  vertical, strike 75, T 6, one depth (3 km), L/W 0.5: width capped at 6 km
VB = [source_block("VB1", 9, "grid_point.dat", 90, ([30], [1.0]), 0, 20, 6.0, 6.1, 1, 20,
                   (-4.0, 1.0), (-888, 2.0, 0.0)),
      source_block("VB2", 9, "grid_point.dat", 45, ([120], [1.0]), 0, 20, 6.0, 6.1, 1, 20,
                   (-4.0, 1.0), (-888, 2.0, 0.0)),
      source_block("VB3", 9, "grid_point.dat", 60, ([200], [1.0]), 0, 20, 6.0, 6.1, 1, 10,
                   (-4.0, 1.0), (-888, 112.2 / 15.0 ** 2, 0.0), depth_model="2  0.0  5.0  10.0"),
      source_block("VB4", 9, "grid_point.dat", 90, ([75], [1.0]), 0, 6, 6.0, 6.1, 1, 6,
                   (-4.0, 1.0), (-888, 0.5, 0.0))]
write_case("VB_SingleRupture", "Type 9 single ruptures (independent Rrup check)", VB,
           {"grid_point.dat": (SITE[0] + 0.12, SITE[1] + 0.04, 1, 1, 0.0001, 1.0)})

# VC: as VB, with the hypocentre off the rupture centre
#   VC1  as VB2 but strike 300 (dip 45 away from the site, so Rrup is to the
#        top edge; hypocentre 10 km, L/W 2), HDR 2/3: the rupture's top is
#        2/3 W up dip of the hypocentre, inside the zone
#   VC2  as VB3 (dip 60, strike 200, hypocentre 5 km, W 15 km), HDR 0.9: the
#        top would be 6.7 km above the surface, so it is moved down to 0
VC = [source_block("VC1", 9, "grid_point.dat", 45, ([300], [1.0]), 0, 20, 6.0, 6.1, 1, 20,
                   (-4.0, 1.0), (-888, 2.0, 0.0), extra="0.666667"),
      source_block("VC2", 9, "grid_point.dat", 60, ([200], [1.0]), 0, 20, 6.0, 6.1, 1, 10,
                   (-4.0, 1.0), (-888, 112.2 / 15.0 ** 2, 0.0), depth_model="2  0.0  5.0  10.0",
                   extra="0.9")]
write_case("VC_Hdr", "Type 9 single ruptures with the hypocentre off centre (HDR)", VC,
           {"grid_point.dat": (SITE[0] + 0.12, SITE[1] + 0.04, 1, 1, 0.0001, 1.0)})

# VD: NGA-East with and without the ZTOR adjustment, ZTOR bins of 1 km
#   VD1  as VB3 (top moved to the surface): ZTOR 0
#   VD2  as VB2 with HDR 0.1: ZTOR = 10 - 0.1 W sin(45) = 9.47 km
#   VD3, VD4  the VA type-9 grid with and without ZTOR bins
VD = [source_block("VD1", 9, "grid_point.dat", 60, ([200], [1.0]), 0, 20, 6.0, 6.1, 1, 10,
                   (-4.0, 1.0), (-888, 112.2 / 15.0 ** 2, 0.0), depth_model="2  0.0  5.0  10.0",
                   extra="0.5  1.0"),
      source_block("VD2", 9, "grid_point.dat", 45, ([120], [1.0]), 0, 20, 6.0, 6.1, 1, 20,
                   (-4.0, 1.0), (-888, 2.0, 0.0), extra="0.1  1.0"),
      source_block("VD3", 9, "grid_block.dat", 60, STR5, 1, 15, 5.0, 6.5, -999, -999,
                   (-4.25, 1.0), (-777, -1.931, 0.349), extra="0.5  1.0"),
      source_block("VD4", 9, "grid_block.dat", 60, STR5, 1, 15, 5.0, 6.5, -999, -999,
                   (-4.25, 1.0), (-777, -1.931, 0.349))]
write_case("VD_ZtorAdj", "NGA-East with and without the ZTOR adjustment", VD,
           {"grid_point.dat": (SITE[0] + 0.12, SITE[1] + 0.04, 1, 1, 0.0001, 1.0),
            "grid_block.dat": (SITE[0] - 0.5, SITE[1] - 0.5, 10, 10, 0.1, 1.0)}, gmms=GMM_ZTOR)

# VE_PolySingle: polygons of 0.002 deg (smaller than the 1 km lattice step, so
# one epicentre, at the mean vertex), one magnitude (6.05; VE2 7.95), one depth.
#   VE1  near the site (as VB1): vertical, strike 30, T 20, L/W 2
#   VE2  3 deg east of the site, vertical, strike 160, T 10, area 10^(-4.4+M)
#        (L about 350 km): the nearest point of the trace is about 150 km
#        along strike from the epicentre, so a 1.7 deg turn of the strike (the
#        angle between north there and at the site) moves it about 3 km
def square(lon, lat, d=0.002):
    return [(lon, lat), (lon + d, lat), (lon + d, lat + d), (lon, lat + d), (lon, lat)]


VE_P1 = square(SITE[0] + 0.12, SITE[1] + 0.04)
VE_P2 = square(SITE[0] + 3.0, SITE[1] + 0.5)
VE = [source_block("VE1", 10, None, 90, ([30], [1.0]), 0, 20, 6.0, 6.1, 1, 20,
                   (-4.0, 1.0), (-888, 2.0, 0.0), poly=VE_P1, edges="0"),
      source_block("VE2", 10, None, 90, ([160], [1.0]), 0, 10, 7.9, 8.0, 1, 10,
                   (-4.4, 1.0), (-888, 50.0, 0.0), poly=VE_P2, edges="0")]
write_case("VE_PolySingle", "Type 10 single ruptures (independent Rrup check)", VE, {},
           levels="""8
0.0001  0.001  0.01  0.03  0.05  0.1  0.2  0.5""")

# VE_PolyEdges: rectangle from 20 km east of the site, 0.5 x 0.3 deg (about
# 46 x 33 km), the site at its middle latitude; M 6.9-7.0 (one magnitude,
# 6.95), area 10^(-4.0+M) = 891 km^2 with W capped at T = 30 km: L = 29.7 km;
# strike 90 (E-W), vertical, 2 km lattice. Edges in vertex order: S, E, N, W.
#   VE3  leaky
#   VE4  strict
#   VE5  only the west edge strict
#   VE6  strict, a zone 0.2 deg (18 km) wide, narrower than L: cut ruptures
#   VE7  as VE3, source type 2 (point sources)
#   VE8  strict, a zone 18 km wide and 60 km long rotated to strike 40, about
#        2 deg north-east of the site, with strike-40 ruptures: no rupture
#        fits along strike, and some lattice points (inside in longitude and
#        latitude) are just outside the zone in the site frame
#   VE9  only the west edge strict, a zone 0.1 deg (9 km) wide: no rupture
#        fits, so each is put with its west end on the west edge
DX = 20.0 / (111.12 * __import__("math").cos(__import__("math").radians(SITE[1])))
LON0 = SITE[0] + DX


def rect(w, h=0.3):
    return [(LON0, SITE[1] - h / 2), (LON0 + w, SITE[1] - h / 2), (LON0 + w, SITE[1] + h / 2),
            (LON0, SITE[1] + h / 2), (LON0, SITE[1] - h / 2)]


def rotated(lon, lat, length, width, strike):
    """Rectangle (km) centred at (lon, lat), long axis along strike."""
    m = __import__("math")
    kx, ky = 111.12 * m.cos(m.radians(lat)), 111.12
    s, c = m.sin(m.radians(strike)), m.cos(m.radians(strike))
    pts = []
    for a, b in [(-1, -1), (1, -1), (1, 1), (-1, 1), (-1, -1)]:
        x = a * length / 2 * s + b * width / 2 * c
        y = a * length / 2 * c - b * width / 2 * s
        pts.append((lon + x / kx, lat + y / ky))
    return pts


VE_ROT = rotated(SITE[0] + 2.0, SITE[1] + 1.5, 60.0, 18.0, 40.0)
VEK = dict(dip=90, strikes=([90], [1.0]), both=1, thick=30, mmin=6.9, mmax=7.0, hx=1, hz=30,
           area=(-4.0, 1.0), width=(-888, 0.5, 0.0), step=2.0)
VEE = [source_block("VE3", 10, None, poly=rect(0.5), edges="0", **VEK),
       source_block("VE4", 10, None, poly=rect(0.5), edges="1", **VEK),
       source_block("VE5", 10, None, poly=rect(0.5), edges="0  0  0  1", **VEK),
       source_block("VE6", 10, None, poly=rect(0.2), edges="1", **VEK),
       source_block("VE7", 2, None, poly=rect(0.5), **VEK),
       source_block("VE8", 10, None, poly=VE_ROT, edges="1",
                    **dict(VEK, strikes=([40], [1.0]), area=(-3.6, 1.0))),
       source_block("VE9", 10, None, poly=rect(0.1), edges="0  0  0  1", **VEK)]
write_case("VE_PolyEdges", "Type 10 strict and leaky edges", VEE, {},
           levels="""6
0.00001  0.001  0.01  0.05  0.1  0.3""")

# VF: a 0.4 x 0.4 deg grid (0.1 deg cells) from 0.1 deg east of the site. The
# rectangle passes through the middle of the outer cells, so each outer cell's
# rate is on half of it (a quarter at the corners).
VF0 = (SITE[0] + 0.1, SITE[1] - 0.2)
VF_BOX = [(VF0[0] + a, VF0[1] + b) for a, b in ((0.05, 0.05), (0.35, 0.05), (0.35, 0.35), (0.05, 0.35))]
VF_AROUND = [(VF0[0] + a, VF0[1] + b) for a, b in ((-0.1, -0.1), (0.5, -0.1), (0.5, 0.5), (-0.1, 0.5), (-0.1, -0.1))]
VF_TRI = [(VF0[0] + a, VF0[1] + b) for a, b in ((0.38, 0.01), (0.38, 0.39), (0.02, 0.39))]


def vf_rows(d, inside):
    """0.1 deg cells of rate 1, or their rate on the 0.05 deg cells inside the rectangle."""
    if not inside:
        return [f"{VF0[0] + i * d:10.4f}{VF0[1] + j * d:10.4f}{1.0:12.4e}" for i in range(4) for j in range(4)]
    rows = []
    for i in range(1, 7):
        for j in range(1, 7):
            share = (1.0 if i in (1, 6) else 0.5) * (1.0 if j in (1, 6) else 0.5)
            rows.append(f"{VF0[0] + i * d:10.4f}{VF0[1] + j * d:10.4f}{share:12.4e}")
    return rows


VF = []
for name, stype, grid in (("VF1", 3, "grid_box.dat"), ("VF2", 3, "grid_fine.dat"), ("VF3", 9, "grid_box.dat"),
                          ("VF4", 9, "grid_fine.dat"), ("VF5", 9, "grid_around.dat"), ("VF6", 9, "grid_whole.dat"),
                          ("VF7", 3, "grid_tri.dat")):
    VF.append(source_block(name, stype, grid, 90, STR5 if stype == 9 else None, 1, 15, 5.0, 6.5, -999, -999,
                           (-4.25, 1.0), (-777, -1.931, 0.349), step=0.05))
write_case("VF_GridClip", "Grid cells clipped to the zone boundary", VF, {},
           levels="""6
0.00001  0.001  0.01  0.05  0.1  0.3""")
VF_IN = os.path.join(ROOT, "VF_GridClip", "Input")
write_grid(os.path.join(VF_IN, "grid_box.dat"), vf_rows(0.1, False), 0.1, VF_BOX)
write_grid(os.path.join(VF_IN, "grid_fine.dat"), vf_rows(0.05, True), 0.05)
write_grid(os.path.join(VF_IN, "grid_around.dat"), vf_rows(0.1, False), 0.1, VF_AROUND)
write_grid(os.path.join(VF_IN, "grid_whole.dat"), vf_rows(0.1, False), 0.1)
# only the cells with a part inside the triangle (NE corner beyond its long side)
write_grid(os.path.join(VF_IN, "grid_tri.dat"),
           [r for k, r in enumerate(vf_rows(0.1, False))
            if (min(0.1 * (k // 4 + 1), 0.38) - 0.02) / 0.36 + (min(0.1 * (k % 4 + 1), 0.39) - 0.01) / 0.38 > 1.0],
           0.1, VF_TRI)
