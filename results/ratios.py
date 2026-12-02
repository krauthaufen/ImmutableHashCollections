#!/usr/bin/env python3
"""Compact comparison of FDA and the trie: time of the trie divided by the time of FDA.

usage: ratios.py <dir with the Point/Binary/UnaryBenchmark *-report.csv> > fda-vs-trie.md
"""
import csv
import glob
import os
import re
import statistics
import sys

UNITS = {"ns": 1.0, "us": 1e3, "μs": 1e3, "µs": 1e3, "ms": 1e6, "s": 1e9}
KINDS = ["dense", "sparse", "ascending", "string"]
SUITES = [("PointBenchmark", "Single key operations"), ("BinaryBenchmark", "Binary operations"), ("UnaryBenchmark", "Other operations")]


def number(text):
    m = re.match(r"^([0-9.,]+)\s*(\S+)$", text.strip())
    if not m or m.group(2) not in UNITS:
        return None
    return float(m.group(1).replace(",", "")) * UNITS[m.group(2)]


def main():
    data = {}  # (runtime, suite, op, scenario) -> (kind, n) -> {contender: ns}
    for path in sorted(glob.glob(os.path.join(sys.argv[1], "*-report.csv"))):
        suite = os.path.basename(path).split("-report")[0].split(".")[-1]
        if suite not in dict(SUITES):
            continue
        with open(path, newline="", encoding="utf-8-sig") as f:
            for r in csv.DictReader(f):
                contender, _, op = r["Method"].partition("_")
                key = (r["Runtime"], suite, op, r.get("Scenario") or "")
                data.setdefault(key, {}).setdefault((r["Keys"], int(r["N"])), {})[contender] = number(r["Mean"])
    runtimes = sorted({k[0] for k in data}, key=lambda s: [int(x) for x in re.findall(r"\d+", s)], reverse=True)
    sizes = sorted({c[1] for v in data.values() for c in v})
    print("# FDA against the trie\n")
    print("Time of the trie (`HamtCollections`) divided by the time of FDA 1.2.28 for the same call; below 1 the trie is faster,")
    print("values above 1 are bold. Columns are key kind and number of elements.\n")
    for rt in runtimes:
        ratios = []
        for k, v in data.items():
            if k[0] == rt:
                for c in v.values():
                    if c.get("FDA") and c.get("Hamt"):
                        ratios.append(c["Hamt"] / c["FDA"])
        print("## %s\n" % rt)
        print("%d cases, trie slower in %d (by more than 5%% in %d), median ratio %.2f.\n" % (
            len(ratios), len([r for r in ratios if r > 1.0]), len([r for r in ratios if r > 1.05]), statistics.median(ratios)))
        for suite, title in SUITES:
            keys = [k for k in data if k[0] == rt and k[1] == suite]
            if not keys:
                continue
            print("### %s\n" % title)
            cols = [(kind, n) for kind in KINDS for n in sizes]
            print("| | " + " | ".join("%s %d" % c for c in cols) + " |")
            print("|---|" + "---:|" * len(cols))
            for k in keys:
                cells = []
                for c in cols:
                    v = data[k].get(c, {})
                    if v.get("FDA") and v.get("Hamt"):
                        r = v["Hamt"] / v["FDA"]
                        cells.append(("**%.2f**" if r > 1.0 else "%.2f") % r)
                    else:
                        cells.append("")
                print("| " + k[2] + (", " + k[3] if k[3] else "") + " | " + " | ".join(cells) + " |")
            print()


if __name__ == "__main__":
    main()
