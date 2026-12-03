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
8
0.01  0.03  0.05  0.1  0.2  0.3  0.5  1
1                           Number of GM Models for Atten Type 1
-102  0.0  0.0  1.0  0.0  0  -1  0.503442     jcalc, const1, const2, wt, SigVaradd, mixflag, j_sigma, fix_sigma (AB06 hard rock, fixed sigma)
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

SYSTEM = """{name}
1.0                         Prob Activity
1                           Number of seg models
1.0                           wts for seg models
1                           Number of segments
1                             flags for seg model
"""


def source_block(name, stype, grid, dip, strikes, both, thick, mmin, mmax, hx, hz,
                 area, width, depth_model="0  0.0  0.0  0.0"):
    """One gridded source (type 3 or 9) with an exponential magnitude pdf."""
    lines = [SYSTEM.format(name=name).rstrip("\n"), name,
             f"{stype}  1  1  1.0  0  0          source type, max dist type, atten type, sample step, dirflag, synflag",
             "1.0                         aleatory seg wt",
             f"{dip:g}  0.0                  dip, depth to top",
             grid]
    if stype == 9:
        if isinstance(strikes, int):
            lines.append(f"{strikes}  {both}                      nStrike (negative: evenly spaced), both dip directions")
        else:
            ax, wt = strikes
            lines += [f"{len(ax)}  {both}                      nStrike, both dip directions",
                      "  ".join(f"{a:g}" for a in ax) + "                strikes",
                      "  ".join(f"{w:g}" for w in wt) + "                strike weights"]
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
    with open(path, "w") as f:
        f.write("    1\ntest grid (lon, lat of the SW corner of each cell, rate)\n")
        f.write(f"{len(rows)}  {d:g}  {d:g}\n" + "\n".join(rows) + "\n")


def write_case(case, title, blocks, grids):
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
        f.write(RUN.format(source=src, title=title, lon=SITE[0], lat=SITE[1], case=case))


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
