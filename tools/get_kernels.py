"""Download a few public SPICE kernels from NAIF into data/ for trying peppermill.

    pixi run kernels            # the default set
    pixi run kernels --list     # what would be downloaded
    pixi run kernels --dest DIR

Files already present are skipped. The kernels come from NAIF's generic
kernels (https://naif.jpl.nasa.gov/pub/naif/generic_kernels/) and are not
part of the repository (data/ is in .gitignore).
"""

import argparse
import os
import sys
import urllib.request

BASE = "https://naif.jpl.nasa.gov/pub/naif/generic_kernels/"

# (path under generic_kernels, what it shows in peppermill)
KERNELS = [
    ("lsk/naif0012.tls", "leap seconds (text): enables UTC times"),
    ("spk/planets/de440s.bsp", "planetary ephemeris: SPK type 2, 14 segments, 1849-2150"),
    ("spk/stations/earthstns_itrf93_260814.bsp", "DSN stations: SPK type 9 segments"),
    ("pck/pck00011.tpc", "planetary constants (text)"),
    ("pck/earth_latest_high_prec.bpc", "Earth orientation: binary PCK type 2"),
    ("pck/moon_pa_de440_200625.bpc", "lunar orientation: binary PCK"),
    ("dsk/satellites/phobos_2014_09_22.bds", "Phobos shape: DSK type 2 (plates)"),
]


def download(url, path):
    tmp = path + ".part"
    with urllib.request.urlopen(url, timeout=60) as r, open(tmp, "wb") as f:
        total = int(r.headers.get("Content-Length") or 0)
        done = 0
        while chunk := r.read(1 << 20):
            f.write(chunk)
            done += len(chunk)
            if total:
                print(f"\r  {done / 1e6:7.1f} / {total / 1e6:.1f} MB", end="", flush=True)
    print()
    os.replace(tmp, path)


def main():
    root = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("--dest", default=os.path.join(root, "data"), help="folder for the kernels (default: data/)")
    ap.add_argument("--list", action="store_true", help="list the kernels and exit")
    args = ap.parse_args()
    if args.list:
        for p, what in KERNELS:
            print(f"{p:45s} {what}")
        return
    os.makedirs(args.dest, exist_ok=True)
    failed = 0
    for p, what in KERNELS:
        path = os.path.join(args.dest, os.path.basename(p))
        if os.path.exists(path):
            print(f"have {os.path.basename(p)}")
            continue
        print(f"get  {p}  ({what})")
        try:
            download(BASE + p, path)
        except Exception as e:  # keep going: one missing file is not fatal
            failed += 1
            print(f"  failed: {e}", file=sys.stderr)
    sys.exit(1 if failed else 0)


if __name__ == "__main__":
    main()
