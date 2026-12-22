"""Write the Gulf Coast (GCR) adjustment test inputs in tests/gcr.

GA_Regions
    One source of each type the adjustment covers (1 fault, 2 areal zone,
    8 cluster of three members, 9 gridded, 10 areal zone with virtual
    ruptures), 250-700 km from the site, with two made-up regions in the
    format of the NGA-East files:
      Large: two parts joined by a neck, so that a straight path to the north
             leaves it and enters it again;
      Small: a box around the site.
    scripts/test_gcr.py works out each source's path and compares the hazard
    with that of the four branches written out as four GMMs with constant
    shifts, run without the adjustment.

Usage (from the repository root): python tests/gcr/make_inputs.py tests/gcr
"""
import importlib.util
import os
import sys
import tempfile

ROOT = os.path.abspath(sys.argv[1])  # tests/gcr
CASE = "GA_Regions"


def load(path, *args):
    """Import a make_inputs.py, whose files go to a temporary folder."""
    argv = sys.argv
    with tempfile.TemporaryDirectory() as tmp:
        sys.argv = [path, tmp]
        spec = importlib.util.spec_from_file_location("mk_" + args[0], path)
        mod = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(mod)
    sys.argv = argv
    return mod


vr = load(os.path.join(ROOT, "..", "virtrup", "make_inputs.py"), "virtrup")
cl = load(os.path.join(ROOT, "..", "cluster", "make_inputs.py"), "cluster")

LON, LAT = vr.SITE  # -90, 35

# Large: around the site up to 36 N, a neck 0.4 deg wide at -92, and a part
# from 37.5 N up. Straight north of the site: in to 36 N, out to 37.5 N, in.
LARGE = [(-93.0, 33.0), (-88.0, 33.0), (-88.0, 36.0), (-91.8, 36.0), (-91.8, 37.5), (-86.0, 37.5),
         (-86.0, 42.0), (-93.0, 42.0), (-93.0, 33.0)]
SMALL = [(-91.5, 34.0), (-87.0, 34.0), (-87.0, 35.5), (-91.5, 35.5), (-91.5, 34.0)]
GAMMA = [("0.1", -2.67e-4), ("1", -6.42e-4), ("10", -1.11e-3), ("100", -9.20e-4), ("PGA", -9.12e-4),
         ("PGV", -4.95e-4)]


def box(lon, lat, w, h):
    return [(lon, lat), (lon + w, lat), (lon + w, lat + h), (lon, lat + h), (lon, lat)]


ONE = dict(both=0, thick=20, mmin=7.0, mmax=7.5, hx=1, hz=5, area=(-4.25, 1.0), width=(-888, 2.0, 0.0))
FAULT = [(-90.6, 39.0), (-90.0, 39.3), (-89.4, 39.9)]
MEMBERS = [[(-90.0, 39.0), (-89.6, 39.4)]] * 3  # equal, so that one set of shifts applies to the cluster
MEM = dict(ftype=0.0, mag_model=3, mpdf1=0.0, ref_mag=7.5, min_mag=7.45, step=1.0, n_area=1, sig_area=0.0)


def main():
    d = os.path.join(ROOT, CASE, "Input")
    os.makedirs(os.path.join(d, "regions"), exist_ok=True)
    # Same line ends as the NGA-East files (CR in the polygons)
    for name, poly in (("Large", LARGE), ("Small", SMALL)):
        with open(os.path.join(d, "regions", f"NGAE_GCR_{name}.csv"), "w", newline="") as f:
            f.write("\r".join(["Lon,Lat"] + [f"{x:.4f},{y:.4f}" for x, y in poly]))
    with open(os.path.join(d, "regions", "DASG_GCR_Adjustment.csv"), "w", newline="") as f:
        f.write("\r\n".join(["Frequency,gamma"] + [f"{a},{g:.2E}" for a, g in GAMMA]) + "\r\n")

    vr.grid_file(os.path.join(d, "grid_cell.dat"), LON + 0.1, LAT + 4.0, 1, 1, 0.01, 1.0)
    blocks = [
        cl.member_block("GA_T1", FAULT, 90.0, cluster=False, **MEM),
        vr.source_block("GA_T2", 2, None, 90, None, poly=box(-90.5, 38.5, 1.0, 0.5), step=2.0, **ONE),
        cl.SYSTEM_HEADER.format(name="GA_T8", n=3, flags="1 1 1") + "".join(
            cl.member_block(f"GA_T8_{i+1}", t, 90.0, cluster=True, **MEM) for i, t in enumerate(MEMBERS)),
        vr.source_block("GA_T9", 9, "grid_cell.dat", 90, ([30], [1.0]), step=1.0, **ONE),
        vr.source_block("GA_T10", 10, None, 90, ([30], [1.0]), poly=box(-90.5, 38.5, 1.0, 0.5), edges="0",
                        step=2.0, **ONE)]
    with open(os.path.join(d, f"Source_{CASE}.txt"), "w") as f:
        f.write(f"1                          iCoor (0=x,y 1=long,lat)\n{len(blocks)}                          "
                "Number of fault systems\n" + "".join(blocks))
    # Three periods: 0.2 s has a gamma between table values
    run = vr.RUN.format(source=f"Source_{CASE}.txt", title="Gulf Coast adjustment, one source of each type",
                        lon=LON, lat=LAT, case=CASE, gmms=vr.GMM_AB06, levels="@")
    head, tail = run.split("1  1                        nProb, nAttenType\n")
    one = tail[:tail.index("0                           psCorFlag")]
    levels = "8\n0.0001  0.001  0.003  0.01  0.03  0.05  0.1  0.3"
    probs = "".join(one.replace("0.0  8  0  0 ", f"{p}  8  0  0 ", 1).replace("@", levels) for p in ("0.0", "0.2", "1.0"))
    run = (head + "3  1                        nProb, nAttenType\n" + probs
           + tail[tail.index("0                           psCorFlag"):])
    soil = "0                           soil amp\n"
    assert run.count(soil) == 1
    run = run.replace(soil, soil + "GCR  2  1  2                mode, path classes, path of the gridded zones (2 = all pieces)\nregions\n")
    with open(os.path.join(d, f"Run_{CASE}.txt"), "w") as f:
        f.write(run)


main()
