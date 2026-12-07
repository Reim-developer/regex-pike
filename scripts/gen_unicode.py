#!/usr/bin/env python3
"""Generate src/Text/Regex/Pike/Unicode/Tables.hs from UCD 16.0.0.

Reads the pinned UCD files in data/ucd/ (see scripts/fetch_ucd.py)
and emits sorted, merged code-point range tables: general categories,
scripts, script extensions, boolean properties, ages, simple case
folding pairs, and the derived word/digit/space range sets.

Usage: python3 scripts/gen_unicode.py
"""
import os
import re
import sys

UCD_VERSION = "16.0.0"
MAX_CP = 0x10FFFF


def norm(name: str) -> str:
    return re.sub(r"[-_ ]", "", name).lower()


def parse_range(field: str):
    field = field.strip()
    if ".." in field:
        lo, hi = field.split("..")
        return int(lo, 16), int(hi, 16)
    v = int(field, 16)
    return v, v


def merge(ranges):
    ranges = sorted(ranges)
    out = []
    for lo, hi in ranges:
        if out and lo <= out[-1][1] + 1:
            out[-1] = (out[-1][0], max(out[-1][1], hi))
        else:
            out.append((lo, hi))
    return out


def read_lines(path):
    with open(path, encoding="utf-8") as fh:
        for line in fh:
            line = line.split("#", 1)[0].strip()
            if line:
                yield line


def load_gc(ucd):
    gc = {}
    pending = None
    for line in read_lines(os.path.join(ucd, "UnicodeData.txt")):
        f = line.split(";")
        cp = int(f[0], 16)
        cat = f[2]
        if f[1].endswith(", First>"):
            pending = (cp, cat)
            continue
        if f[1].endswith(", Last>"):
            lo, cat0 = pending
            gc.setdefault(cat0, []).append((lo, cp))
            pending = None
            continue
        gc.setdefault(cat, []).append((cp, cp))
    # One-letter categories are unions of two-letter categories.
    for cat in list(gc):
        gc.setdefault(cat[0], []).extend(gc[cat])
    return {k: merge(v) for k, v in gc.items()}


def load_property_file(path):
    props = {}
    for line in read_lines(path):
        f = [x.strip() for x in line.split(";")]
        props.setdefault(f[1], []).append(parse_range(f[0]))
    return {k: merge(v) for k, v in props.items()}


def load_scripts(ucd):
    scripts = {}
    for line in read_lines(os.path.join(ucd, "Scripts.txt")):
        f = [x.strip() for x in line.split(";")]
        scripts.setdefault(f[1], []).append(parse_range(f[0]))
    return {k: merge(v) for k, v in scripts.items()}


def load_script_extensions(ucd, code_to_long):
    ext = {}
    for line in read_lines(os.path.join(ucd, "ScriptExtensions.txt")):
        f = [x.strip() for x in line.split(";")]
        rng = parse_range(f[0])
        for code in f[1].split():
            long = code_to_long.get(code, code)
            ext.setdefault(long, []).append(rng)
    return {k: merge(v) for k, v in ext.items()}


def load_ages(ucd):
    ages = {}
    for line in read_lines(os.path.join(ucd, "DerivedAge.txt")):
        f = [x.strip() for x in line.split(";")]
        ages.setdefault(f[1], []).append(parse_range(f[0]))
    return {k: merge(v) for k, v in ages.items()}


def load_folding(ucd):
    pairs = []
    for line in read_lines(os.path.join(ucd, "CaseFolding.txt")):
        f = [x.strip() for x in line.split(";")]
        if f[1] in ("C", "S"):
            pairs.append((int(f[0], 16), int(f[2], 16)))
    return sorted(pairs)


def load_aliases(ucd):
    gc_long = {}
    sc_long = {}
    for line in read_lines(os.path.join(ucd, "PropertyValueAliases.txt")):
        f = [x.strip() for x in line.split(";")]
        if f[0] == "gc":
            gc_long[f[1]] = f[2]
        elif f[0] == "sc":
            sc_long[f[1]] = f[2]
    return gc_long, sc_long


def complement(ranges):
    out = []
    nxt = 0
    for lo, hi in ranges:
        if lo > nxt:
            out.append((nxt, lo - 1))
        nxt = max(nxt, hi + 1)
    if nxt <= MAX_CP:
        out.append((nxt, MAX_CP))
    # Surrogate code points are not scalar values; exclude them.
    out = merge(out)
    res = []
    for lo, hi in out:
        if hi < 0xD800 or lo > 0xDFFF:
            res.append((lo, hi))
        else:
            if lo < 0xD800:
                res.append((lo, 0xD7FF))
            if hi > 0xDFFF:
                res.append((0xE000, hi))
    return res


def union(*sets):
    allr = []
    for s in sets:
        allr.extend(s)
    return merge(allr)


def hs_ranges(ranges):
    return "[" + ",".join(f"({lo},{hi})" for lo, hi in ranges) + "]"


def hs_table(name, entries):
    lines = [f"{name} :: [(String, [(Word32, Word32)])]", f"{name} = ["]
    for i, (key, ranges) in enumerate(entries):
        comma = "," if i < len(entries) - 1 else ""
        lines.append(f'  ("{key}", {hs_ranges(ranges)}){comma}')
    lines.append("  ]")
    return "\n".join(lines)


def main() -> int:
    here = os.path.dirname(os.path.abspath(__file__))
    ucd = os.path.join(here, "..", "data", "ucd")
    out_path = os.path.join(
        here, "..", "src", "Text", "Regex", "Pike", "Unicode", "Tables.hs"
    )
    gc = load_gc(ucd)
    gc_long, sc_long = load_aliases(ucd)
    code_to_long = dict(sc_long)
    scripts = load_scripts(ucd)
    script_ext = load_script_extensions(ucd, code_to_long)
    props = {}
    props.update(load_property_file(os.path.join(ucd, "PropList.txt")))
    props.update(load_property_file(os.path.join(ucd, "DerivedCoreProperties.txt")))
    ages = load_ages(ucd)
    folding = load_folding(ucd)

    # Cn (unassigned) is the complement of all assigned categories.
    assigned = union(*[v for k, v in gc.items() if len(k) == 2])
    gc["Cn"] = complement(assigned)
    gc["C"] = union(gc.get("C", []), gc["Cn"])

    word = union(
        props["Alphabetic"],
        gc["M"],
        gc["Nd"],
        gc["Pc"],
        props["Join_Control"],
    )
    digit = gc["Nd"]
    space = props["White_Space"]

    gc_entries = []
    for code in sorted(gc):
        gc_entries.append((norm(code), gc[code]))
        if code in gc_long:
            gc_entries.append((norm(gc_long[code]), gc[code]))

    script_entries = []
    for long in sorted(scripts):
        script_entries.append((norm(long), scripts[long]))
    for code, long in sorted(sc_long.items()):
        if long in scripts:
            script_entries.append((norm(code), scripts[long]))

    ext_entries = []
    for long in sorted(script_ext):
        ext_entries.append((norm(long), script_ext[long]))
    for code, long in sorted(sc_long.items()):
        if long in script_ext:
            ext_entries.append((norm(code), script_ext[long]))

    prop_entries = [(norm(k), v) for k, v in sorted(props.items())]
    age_entries = [(k, v) for k, v in sorted(ages.items())]

    header = f"""-- GENERATED by scripts/gen_unicode.py from UCD {UCD_VERSION} -- do not edit.
-- Regeneration: python3 scripts/fetch_ucd.py && python3 scripts/gen_unicode.py
--
-- Range tables for Unicode property lookup. Keys are normalized
-- property names: lower case with '-', '_' and ' ' removed. Ranges
-- are sorted, disjoint and merged, over Unicode scalar values.
module Text.Regex.Pike.Unicode.Tables
  ( gcTable
  , scriptTable
  , scriptExtTable
  , propTable
  , ageTable
  , foldPairs
  , wordRanges
  , digitRanges
  , spaceRanges
  , unicodeVersion
  ) where

import Data.Word (Word32)

-- | Unicode version of the generated property tables.
unicodeVersion :: String
unicodeVersion = "{UCD_VERSION}"
"""
    body = "\n\n".join(
        [
            hs_table("gcTable", gc_entries),
            hs_table("scriptTable", script_entries),
            hs_table("scriptExtTable", ext_entries),
            hs_table("propTable", prop_entries),
            hs_table("ageTable", age_entries),
            "foldPairs :: [(Word32, Word32)]\nfoldPairs = "
            + hs_ranges(folding),
            "wordRanges :: [(Word32, Word32)]\nwordRanges = " + hs_ranges(word),
            "digitRanges :: [(Word32, Word32)]\ndigitRanges = " + hs_ranges(digit),
            "spaceRanges :: [(Word32, Word32)]\nspaceRanges = " + hs_ranges(space),
        ]
    )
    os.makedirs(os.path.dirname(out_path), exist_ok=True)
    with open(out_path, "w", encoding="utf-8") as fh:
        fh.write(header + "\n" + body + "\n")
    print(f"wrote {out_path}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
