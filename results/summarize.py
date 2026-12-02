#!/usr/bin/env python3
"""Turns the BenchmarkDotNet CSV reports of a run into markdown tables.

usage: summarize.py <dir with *-report.csv> > results.md
"""
import csv
import glob
import os
import re
import sys

UNITS = {"ns": 1.0, "us": 1e3, "μs": 1e3, "µs": 1e3, "ms": 1e6, "s": 1e9}
BYTES = {"B": 1.0, "KB": 1024.0, "MB": 1024.0 ** 2, "GB": 1024.0 ** 3}

# hash map suites: class name -> (title, time is divided by N)
HASH = {
    "AddBenchmark": ("add", True),
    "UpdateBenchmark": ("update", True),
    "RemoveBenchmark": ("remove", True),
    "PositiveLookupBenchmark": ("lookup (existing)", True),
    "NegativeLookupBenchmark": ("lookup (missing)", True),
    "OfArrayBenchmark": ("ofArray", True),
    "ToArrayBenchmark": ("toArray", True),
    "ComputeDeltaBenchmark": ("computeDelta (10 edits)", False),
    "ApplyDeltaBenchmark": ("applyDelta (10 edits)", False),
}


def number(text, table):
    text = text.strip().replace(",", "")
    m = re.match(r"^([0-9.]+)\s*(\S+)$", text)
    if not m or m.group(2) not in table:
        return None
    return float(m.group(1)) * table[m.group(2)]


def fmt_time(ns):
    if ns is None:
        return "n/a"
    if ns < 1e3:
        return "%.1f ns" % ns
    if ns < 1e6:
        return "%.2f us" % (ns / 1e3)
    if ns < 1e9:
        return "%.2f ms" % (ns / 1e6)
    return "%.2f s" % (ns / 1e9)


def fmt_bytes(b):
    if b is None:
        return "n/a"
    if b < 1024:
        return "%.0f B" % b
    if b < 1024 ** 2:
        return "%.1f KB" % (b / 1024)
    return "%.1f MB" % (b / 1024 ** 2)


def load(directory):
    """rows: (suite, op, contender, runtime, n, ns, bytes)"""
    rows = []
    for path in sorted(glob.glob(os.path.join(directory, "*-report.csv"))):
        cls = os.path.basename(path).split("-report")[0].split(".")[-1]
        with open(path, newline="", encoding="utf-8-sig") as f:
            for r in csv.DictReader(f):
                size = r.get("N") or r.get("Count")
                if size is None:
                    continue
                n = int(size)
                ns = number(r["Mean"], UNITS)
                alloc = number(r.get("Allocated", ""), BYTES)
                contender, _, rest = r["Method"].partition("_")
                if cls in HASH:
                    op, per_element = HASH[cls]
                    if per_element and ns is not None:
                        ns /= n
                        alloc = alloc / n if alloc is not None else None
                    rows.append(("hash", op, contender, r["Runtime"], n, ns, alloc))
                elif cls == "BinaryBenchmark":
                    rows.append(("binary", "%s, %s operand, %s keys" % (rest, r["Scenario"], r["Keys"]), contender, r["Runtime"], n, ns, alloc))
                elif cls == "UnaryBenchmark":
                    rows.append(("unary", "%s, %s keys" % (rest, r["Keys"]), contender, r["Runtime"], n, ns, alloc))
                elif cls == "PointBenchmark":
                    if ns is not None:
                        ns /= n
                        alloc = alloc / n if alloc is not None else None
                    rows.append(("point", "%s, %s keys" % (rest, r["Keys"]), contender, r["Runtime"], n, ns, alloc))
                else:
                    rows.append(("ordered", rest, contender, r["Runtime"], n, ns, alloc))
    return rows


def table(rows, value, fmt):
    sizes = sorted({r[4] for r in rows})
    contenders = []
    for r in rows:
        if r[2] not in contenders:
            contenders.append(r[2])
    cell = {(r[2], r[4]): value(r) for r in rows}
    best = {}
    for n in sizes:
        vals = [cell[(c, n)] for c in contenders if cell.get((c, n)) is not None]
        best[n] = min(vals) if vals else None
    out = ["| | " + " | ".join("N = %d" % n for n in sizes) + " |",
           "|---|" + "---:|" * len(sizes)]
    for c in contenders:
        cells = []
        for n in sizes:
            v = cell.get((c, n))
            text = fmt(v)
            if v is not None and best[n] is not None and v <= best[n] * 1.0001:
                text = "**" + text + "**"
            cells.append(text)
        out.append("| " + c + " | " + " | ".join(cells) + " |")
    return "\n".join(out)


def main():
    rows = load(sys.argv[1])
    # newest runtime first (".NET 10.0" before ".NET 8.0")
    runtimes = sorted({r[3] for r in rows},
                      key=lambda s: [int(x) for x in re.findall(r"\d+", s)], reverse=True)
    for suite, title, note in [
        ("hash", "Hash maps", "Time and allocation per element (per call for computeDelta), `int` keys and values."),
        ("point", "FDA against the trie: single key operations", "Time and allocation per element."),
        ("binary", "FDA against the trie: binary operations", "Time and allocation per call. Operands: random = independent with half of the keys in common, disjoint, equal = same content built separately, small = N keys against 10, edit = the first operand after 10 adds and removes."),
        ("unary", "FDA against the trie: other operations", "Time and allocation per call on a collection of N elements."),
        ("ordered", "Ordered maps", "Time per benchmark call, `int` keys and values; F# `Map` is FSharp.Core's."),
    ]:
        mine = [r for r in rows if r[0] == suite]
        if not mine:
            continue
        print("# " + title + "\n\n" + note + " Best value per column in bold.\n")
        ops = []
        for r in mine:
            if r[1] not in ops:
                ops.append(r[1])
        for op in ops:
            print("## " + op + "\n")
            for rt in runtimes:
                sel = [r for r in mine if r[1] == op and r[3] == rt]
                if not sel:
                    continue
                print("**" + rt + ", time**\n")
                print(table(sel, lambda r: r[5], fmt_time) + "\n")
            sel = [r for r in mine if r[1] == op and r[3] == runtimes[0]]
            if any(r[6] for r in sel):
                print("**" + runtimes[0] + ", allocated**\n")
                print(table(sel, lambda r: r[6], fmt_bytes) + "\n")


if __name__ == "__main__":
    main()
