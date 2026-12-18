# Source type 9 tests (virtual finite ruptures)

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
  NGA-East ZTOR adjustment (models 7501-7517) see each bin's own mean ZTOR.
  It makes the runs slower (more bins).

Each rupture is placed with its hypocentre at mid-length and HDR down the width,
and moved along dip, if needed, to fit inside the zone (depth to top, depth to
top + thickness). Rupture length and
width come from the source's rupture area and width relations, with the width
capped at the thickness. The ruptures of each magnitude are binned by
ln(Rrup) (width 0.02), and the ground-motion models are evaluated once per
bin. psCorFlag does not apply to type 9.

All of the input files are written by `make_inputs.py`; edit it, not the inputs:

```
python tests/virtrup/make_inputs.py tests/virtrup
```

`scripts/test_virtrup.py` runs both cases; their outputs are also regression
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
