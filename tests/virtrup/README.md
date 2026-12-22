# Source type 9 and 10 tests (virtual finite ruptures)

Source type 9 is gridded seismicity in which each earthquake is a rectangular
rupture rather than a point (`src/37_VirtRup.f`). Its input is the type-3 input
plus a strike distribution after the grid file name:

```
9  1  1  1.0  0  0          source type, max dist type, atten type, sample step, dirflag, synflag
1.0                         aleatory seg wt
65  0.0                     dip, depth to top
grid.dat                    grid file (as type 3)
5  1                        nStrike, bothDir (1 = each strike also with the opposite dip direction) [, HDR [, dZtor]]
130 0 35 60 90              strikes (deg clockwise from north; the rupture dips to the right)
0.2 0.2 0.4 0.1 0.1         strike weights
...                         the rest as type 3
```

A negative `nStrike` gives `-nStrike` evenly spaced strikes over 0-180 deg
(bothDir = 1) or 0-360 deg (bothDir = 0), with no strike and weight lines.

Two optional values may follow `bothDir` on the same line (a trailing comment is
still allowed):

- `HDR`: the hypocentre's position down the rupture width, as a fraction of the
  width from the top edge (default 0.5: the rupture is centred on the
  hypocentre; 2/3 puts two thirds of the rupture above it).
- `dZtor`: ZTOR bin width in km (default 0: no ZTOR bins). Each Rrup bin is
  split into ZTOR bins, so that ZTOR-dependent ground-motion models such as the
  NGA-East ZTOR adjustment (models 7501-7517 and 7601-7617) see each bin's own mean ZTOR.
  It makes the runs slower (more bins).

Each rupture is placed with its hypocentre at mid-length and HDR down the width,
and moved along dip, if needed, to fit inside the zone (depth to top, depth to
top + thickness). Rupture length and
width come from the source's rupture area and width relations, with the width
capped at the thickness. The ruptures of each magnitude are binned by
ln(Rrup) (width 0.02), and the ground-motion models are evaluated once per
bin. psCorFlag does not apply to type 9.

Strikes are geographic: clockwise from north at the rupture. With longitude and
latitude input (iCoor = 1) HAZ turns each into the site's map frame (the
azimuthal equidistant projection about the site) by the angle between north at
the rupture and the frame's y axis, taken at the centre of each distance bin and
10 deg azimuth sector. A few hundred km east or west of a site this angle is
1-3 deg. With x, y input (iCoor = 0) strikes are used as given.

### Probabilities shared by the sources

For types 9 and 10 with models that depend on magnitude, Rrup and ZTOR only
(NGA-East 7001-7017, 7501-7517 and 7601-7617, with sigmas 7101-7106 or a fixed
sigma), HAZ
computes the exceedance probabilities once per site at nodes of magnitude,
ln(Rrup) (every 0.02) and ZTOR (every 1 km) and shares them between sources,
thickness branches and strikes (`src/39_RupTab.f`). Each bin's rate is split
linearly between the nodes on either side, which keeps its mean Rrup and ZTOR.
The table takes memory in proportion to the numbers of periods, ground-motion
levels and models: about 2.5 GB for the CEUS model with 102 models, 14 levels
and 3 periods. The bins are computed directly instead for any other model, and
with the Gulf Coast adjustment, clusters, synchronous ruptures, directivity or
the PC method. With the Gulf Coast adjustment and models 7501-7517 and
7601-7617 only, the
ZTOR bins are replaced by the mean and variance of the ZTOR adjustment in each
Rrup bin (the variance is added to sigma squared).

### Zone boundary of a gridded source (types 3 and 9)

A grid file may end with the polygon of its source zone, after the last cell:

```
CLIP  50                    number of vertices
-87.27002  31.51676         long, lat (the last may repeat the first)
...
```

A cell cut by the polygon then has its rate only on the sub-cells (of the sample
step's size) whose centres are inside it; the cell's rate is unchanged. Use it when
the rates are those of the parts of the cells inside the zone, as in the CEUS SSC
files. Epicentres are inside the zone; ruptures may extend beyond it. If the part
inside is too small to hold a sub-cell's centre, the sub-cell closest to the
polygon is used. A cell wholly outside the polygon stops the run. The Gulf Coast
path of a cut cell is still that from the whole cell's closest point. Without the
block nothing changes, and older versions of HAZ ignore it (`src/40_GridClip.f`).

## Source type 10 (areal zone with virtual finite ruptures)

Source type 10 is an areal source zone (polygon, as type 2) in which each
earthquake is a rectangular rupture placed as for type 9. Its input is the
type-2 input plus, after the polygon vertices, the type-9 strike lines and one
line of edge flags:

```
10  1  1  2.0  0  0         source type, max dist type, atten type, sample step (lattice spacing, km), dirflag, synflag
1.0                         aleatory seg wt
90.0  0.0                   dip, depth to top
5                           number of vertices
-80.7016  32.8498           vertices (lon, lat); the last may repeat the first
-79.8436  33.3904
-79.5245  33.0279
-80.3809  32.4894
-80.7016  32.8498
1  1  0.666667  1.0         nStrike, bothDir [, HDR [, dZtor]] (as type 9)
52.6                        strikes
1.0                         strike weights
1                           edge flags: one per edge, or one for all (1 strict, 0 leaky)
...                         the rest as type 2
```

Edge `i` joins vertices `i` and `i+1`; the last edge closes the polygon (so a
polygon whose last vertex repeats the first has one edge fewer than vertices).
A strict edge is one that ruptures may not extend beyond; at a leaky edge the
epicentre is inside the zone and the rupture may extend beyond it.

The zone is filled with a lattice of epicentres at the sample-step spacing,
defined in longitude and latitude so that every site sees the same ruptures.
For each magnitude and rupture size HAZ goes over every epicentre, hypocentre
depth (the type-3 depth steps and depth model) and strike, with the exact
rupture position (no distance or azimuth binning), and bins the ruptures by
ln(Rrup) and ZTOR as for type 9. With strict edges, for each strike:

- the ruptures whose surface projection crosses no strict edge are kept, with
  their rates scaled up so that the source's rate is unchanged (the ruptures
  are spread uniformly over the positions that fit);
- if no rupture fits (the zone is narrower than the rupture along strike),
  the ruptures on the longest chords along strike (within one lattice step of
  the longest) are used, each cut to its chord and centred on it; a chord
  that is open at one end (beyond a leaky edge) is taken as the rupture
  length from the strict edge, so the rupture has one end on that edge;
- epicentres outside the polygon in the site frame are not used. The lattice
  is inside the polygon in longitude and latitude, but the polygon's edges are
  straight lines in the site frame, so a lattice point within metres of an
  edge can be just outside it there.

A 1-2 km lattice is enough: a coarser one moves the nearest ruptures by up to
a step. psCorFlag does not apply to type 10.

All of the input files are written by `make_inputs.py`; edit it, not the inputs:

```
python tests/virtrup/make_inputs.py tests/virtrup
```

`scripts/test_virtrup.py` runs all of the cases; their outputs are also regression
references for `scripts/run_tests.py`.

## Cases

### VA_PointLimit

The same 1 x 1 deg grid around the site, M 5.0-6.5, as type 3 with
psCorFlag = 0 and as type 9 with ruptures about 3 m long. Type 9 then places
each earthquake at the same distance and depth as type 3, so the two curves
differ only by the Rrup binning. The test requires them to agree within 1%
(they agree within 0.2%).

### VB_SingleRupture

Type-9 sources on a grid of one tiny cell (one 1 km sub-cell), one magnitude
(6.05), one rupture size, one hypocentre depth and one strike with
bothDir = 0, so each source has exactly one rupture. The test computes each
rupture's Rrup independently (dense sampling of the rectangle) and compares
it with the minimum Rrup in out3 (given to 0.1 km).

- VB1: vertical, strike 30, 20 km thick, hypocentre at 10 km, L/W = 2
- VB2: dip 45, strike 120, 20 km thick, hypocentre at 10 km, L/W = 2
- VB3: dip 60, strike 200, hypocentre at 5 km (triangle depth model), W = 15 km:
  the rupture is moved down 1.5 km to keep its top at the surface
- VB4: vertical, strike 75, 6 km thick, L/W = 0.5: width capped at 6 km

### VC_Hdr

As VB, with the hypocentre off the rupture centre:

- VC1: dip 45, strike 300 (dipping away from the site, so Rrup is to the top
  edge), hypocentre at 10 km, L/W = 2, HDR = 2/3
- VC2: as VB3 with HDR = 0.9: the top would be 6.7 km above the surface, so the
  rupture is moved down to keep its top at 0

### VD_ZtorAdj

NGA-East model 1 with (7501) and without (7001) the ZTOR adjustment, fixed sigma,
ZTOR bins of 1 km. For the two single ruptures (VD1: ZTOR 0; VD2: HDR 0.1, ZTOR
9.5 km) the test recovers the ln-median difference from the two out1 curves and
compares it with NGA-East Eqs. 13-4 to 13-7. For the VA grid with (VD3) and
without (VD4) ZTOR bins, the 7001 curves must agree within 0.5%. Like RTest11,
this case needs the NGA-East median tables (`H.7.1_Median_Models`) in its Input
folder; `scripts/test_virtrup.py` takes them from `NGAEAST_TABLES` or the RTest11
link, and skips the test without them.

The case is also run with a third model of negligible weight, which brings back
the direct calculation; the curves of the first two models must agree with those
from the shared probabilities (within 1% for the single ruptures, which fall
between nodes, and 0.3% for the gridded source with ZTOR bins).

`test_ztor_rs24` runs it with models 7501 and 7601 (7501 plus the Ramos-Sepulveda et
al. 2024 adjustment) at Vs30 3000 and 760 m/s, from the shared probabilities and
directly: the ln-median difference must be that adjustment, and the same as between
7301 and 7001.

### VF_GridClip

Gridded sources with a CLIP polygon, on a 0.4 x 0.4 deg grid of 0.1 deg cells near
the site:

- VF1 (type 3) and VF3 (type 9): a rectangle through the middle of the outer
  cells, against the same rates on 0.05 deg cells inside it (VF2, VF4); within 1%.
  The sample step is 0.05 km, because the sub-cells do not fill a cell exactly.
- VF5, VF6 (type 9): a polygon around the whole grid, against none; identical.
- VF7 (type 3): a triangle; its nearest point gives the minimum distance.

The test also gives a grid a polygon elsewhere, which must stop the run.

### VE_PolySingle

Type-10 sources with a polygon smaller than the lattice step, so each has one
epicentre (the mean of its vertices) and, with one magnitude, depth and strike,
one rupture. The test computes Rrup independently, as for VB.

- VE1: near the site (as VB1): vertical, strike 30, hypocentre at 10 km, L/W = 2
- VE2: 3 deg of longitude east of the site, vertical, strike 160, M 7.95, a
  rupture about 420 km long whose nearest point is about 150 km along strike
  from the epicentre. North there is 1.7 deg from north at the site; taking
  the strike at the site instead would move Rrup by 1.2 km (the test requires
  the geographic strike).

### VE_PolyEdges

A rectangle (0.5 x 0.3 deg) from 20 km east of the site, E-W vertical ruptures
29.7 km long (M 6.95, width capped at the 30 km thickness), 2 km lattice:

- VE3: leaky edges. The nearest ruptures stick out of the zone towards the site
  (minimum Rrup 5.9 km).
- VE4: strict edges. The nearest ruptures stop inside the west edge (22.0 km,
  the first lattice column at which a whole rupture fits).
- VE5: only the west edge strict (flags `0 0 0 1`, edges S, E, N, W): the same
  nearest rupture as VE4; the ruptures may extend beyond the east edge.
- VE6: strict edges, a zone 0.2 deg (18 km) wide, narrower than the rupture: no
  rupture fits, so the ruptures are cut to the zone (minimum Rrup 20.0 km).
- VE7: the VE3 zone as type 2 (point sources).
- VE8: strict edges, a zone 60 x 18 km rotated to strike 40, about 2 deg
  north-east of the site, with strike-40 ruptures 75 km long: no rupture
  fits, so each spans the zone along strike and the nearest is within a
  lattice step of the zone's nearest point.
- VE9: only the west edge strict, a zone 0.1 deg (9 km) wide: no rupture fits
  and the chords are open to the east, so each rupture has its west end on the
  west edge (minimum Rrup 20.0 km).

The ground-motion levels start at 1e-5 g, which every rupture exceeds, so the
hazard there is the source's rate (0.01). The test requires it for every
source (strict edges must not change the rate) and checks the minimum Rrup of
each.
