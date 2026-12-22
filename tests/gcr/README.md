# Gulf Coast (GCR) adjustment tests

`src/38_GulfCoast.f` adds the NGA-East Gulf Coast Region adjustment to the
median ground motions (PEER 2018/08, Section 13.2 and App. H.2), for sites
inside one of the two regions. With R the horizontal path length inside the
region (km), ln(median) changes by

- PEER model (weight 0.67): -0.00221 max(0, R - 100)
- DASG model (0.33): gamma(f) R, gamma interpolated in ln(frequency)

for each of the Large (0.6) and Small (0.4) regions.

## Input

Two optional lines in the run file (45.4) after the soil amplification flag:

```
0                           soil amp
GCR  2  1  2                mode, path classes, path definition of the gridded zones
H.7.2_GCR_Adjustments       folder: NGAE_GCR_Large.csv, NGAE_GCR_Small.csv, DASG_GCR_Adjustment.csv
```

Without them, or at a site outside both regions, nothing changes.

- **mode**: 2 is recommended. The four branches are averaged inside each GMM, so
  the GMM logic tree is not expanded.
  - 2: source types 1, 2, 8 and 10 average the exceedance probability over the
    four branches (the members of a cluster are combined on each branch first).
    Type 9 uses one mean shift for each Rrup and ZTOR bin and adds the variance
    of the shift to that of the ground motion.
  - 3: as 2, with the four branches for type 9 too (slower).
  - 1: one mean shift everywhere. Poor for distant sources well inside a region.
- **path classes**: 1 is enough. A larger number splits each type-9 bin by size
  of adjustment (slower).
- **path definition of the gridded zones** (type 9): 1 = from the site to the
  first crossing of the boundary; 2 = every piece of the path inside the region.

Paths: types 1, 2, 8 and 10 have one path per source, from its closest point to
the site, with R to the first crossing. Type 9 has one path per grid cell, from
the cell's closest point.

The mean hazard includes the four branches; the fractiles leave out their
uncertainty. Mean hazard steps at a region's boundary, because a site outside
has no adjustment. Other source types, synchronous rupture and the PC method
stop with a message at a site inside a region.

## Case GA_Regions

One source of each type, 350-500 km north of the site, and two made-up regions.
The path north leaves the Large region and enters it again, so the two path
definitions differ. Inputs are written by `make_inputs.py`.

`scripts/test_gcr.py` works out the paths and shifts independently and compares
each source's hazard with a run without the adjustment in which the four
branches are written out as four GMMs with constant shifts:

- types 1, 2, 8 and 10: within 0.5%;
- type 9, mode 3: within 1%; mode 2: within 2% for exceedance probabilities
  (given an earthquake) above 0.01 and 10% above 1e-4;
- a site outside both regions: all output files identical to a run without the
  adjustment.

`Output` holds reference files for `scripts/run_tests.py`.
