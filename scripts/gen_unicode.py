#!/usr/bin/env python3
"""Generate Haskell Unicode tables from pinned UCD 16.0.0 files.

Reads data/ucd/*.txt (see scripts/fetch_ucd.py) and writes modules
under src/Text/Regex/Pike/Unicode/Tables/:

  Core.hs          gc/script/scriptExt/age/block tables (legacy shapes)
  Properties.hs    enumerated + binary property tables, aliases
  Folding.hs       simple and full case folding
  Decomposition.hs canonical decomposition + combining class
  Segmentation.hs  GCB/WB/SB/InCB value maps, Extended_Pictographic
  Names.hs         packed character names, aliases, named sequences
  Mappings.hs      case mappings, numeric values, bidi glyph tables

Python standard library only. Usage: python3 scripts/gen_unicode.py
"""
import os
import re
import sys
from fractions import Fraction

HERE = os.path.dirname(os.path.abspath(__file__))
UCD = os.path.join(HERE, "..", "data", "ucd")
OUT = os.path.join(HERE, "..", "src", "Text", "Regex", "Pike", "Unicode", "Tables")

MAXCP = 0x10FFFF


def read(name):
    with open(os.path.join(UCD, name), encoding="utf-8") as fh:
        return fh.read()


def parse_range(text):
    text = text.strip()
    if ".." in text:
        lo, hi = text.split("..")
        return int(lo, 16), int(hi, 16)
    v = int(text, 16)
    return v, v


def merge_ranges(ranges):
    ranges = sorted(ranges)
    out = []
    for lo, hi in ranges:
        if out and lo <= out[-1][1] + 1:
            out[-1] = (out[-1][0], max(out[-1][1], hi))
        else:
            out.append((lo, hi))
    return out


def subtract(a, b):
    out = []
    for lo, hi in merge_ranges(a):
        cur = lo
        for blo, bhi in merge_ranges(b):
            if bhi < cur:
                continue
            if blo > hi:
                break
            if blo > cur:
                out.append((cur, blo - 1))
            cur = max(cur, bhi + 1)
        if cur <= hi:
            out.append((cur, hi))
    return merge_ranges(out)


def complement(ranges):
    ranges = merge_ranges(ranges)
    out = []
    nxt = 0
    for lo, hi in ranges:
        if lo > nxt:
            out.append((nxt, lo - 1))
        nxt = max(nxt, hi + 1)
    if nxt <= MAXCP:
        out.append((nxt, MAXCP))
    return subtract(out, [(0xD800, 0xDFFF)])


def data_lines(text):
    for line in text.splitlines():
        line = line.split("#", 1)[0].strip()
        if line:
            yield [f.strip() for f in line.split(";")]


def parse_property_file(name):
    """Yield (lo, hi, fields) for range-first UCD files."""
    for fields in data_lines(read(name)):
        lo, hi = parse_range(fields[0])
        yield lo, hi, fields


def collect_ranges(items):
    """items: iterable of (value, lo, hi) -> {value: merged ranges}"""
    acc = {}
    for value, lo, hi in items:
        acc.setdefault(value, []).append((lo, hi))
    return {v: merge_ranges(rs) for v, rs in acc.items()}


# ---------------------------------------------------------------- aliases

def parse_value_aliases():
    """prop -> {alias: canonical long value}"""
    aliases = {}
    for fields in data_lines(read("PropertyValueAliases.txt")):
        prop, short, long = fields[0], fields[1], fields[2]
        m = aliases.setdefault(prop, {})
        m[short] = long
        m[long] = long
        for extra in fields[3:]:
            if extra:
                m[extra] = long
    return aliases


def parse_property_aliases():
    """alias -> canonical long property name"""
    out = {}
    for fields in data_lines(read("PropertyAliases.txt")):
        short, long = fields[0], fields[1]
        out[short] = long
        out[long] = long
        for extra in fields[2:]:
            if extra:
                out[extra] = long
    return out


VALIAS = parse_value_aliases()
PALIAS = parse_property_aliases()


def canon_value(prop_short, value):
    return VALIAS.get(prop_short, {}).get(value, value)


# ---------------------------------------------------------------- UnicodeData

def parse_unicode_data():
    rows = {}
    ranges = []
    first = None
    for line in read("UnicodeData.txt").splitlines():
        if not line.strip():
            continue
        f = line.split(";")
        cp = int(f[0], 16)
        name = f[1]
        if name.endswith(", First>"):
            first = (cp, f)
            continue
        if name.endswith(", Last>"):
            fcp, ff = first
            ranges.append((fcp, cp, ff[1]))
            for c in range(fcp, cp + 1):
                rows[c] = ff
            first = None
            continue
        rows[cp] = f
    return rows, ranges


UD, UD_RANGES = parse_unicode_data()


def ud_field(cp, idx):
    row = UD.get(cp)
    return row[idx] if row else ""


# ---------------------------------------------------------------- emitters

def packed_words(values):
    return '"' + " ".join(str(v) for v in values) + '"'


def hs_ranges(ranges):
    flat = [x for lo, hi in ranges for x in (lo, hi)]
    return f"decodePairs {packed_words(flat)}"


def hs_pairs(pairs):
    flat = [x for a, b in pairs for x in (a, b)]
    return f"decodePairs {packed_words(flat)}"


def hs_triples_packed(triples):
    flat = [x for a, b, c in triples for x in (a, b, c)]
    return f"decodeTriples {packed_words(flat)}"


def hs_word_lists(lists):
    flat = []
    for cp, ws in lists:
        flat.append(cp)
        flat.append(len(ws))
        flat.extend(ws)
    return f"decodeWordLists {packed_words(flat)}"


def hs_text(s):
    return '"' + s.replace("\\", "\\\\").replace('"', '\\"') + '"'


def hs_table(name, entries, ty="[(T.Text, [(Word32, Word32)])]"):
    body = ",\n    ".join(
        f"({hs_text(k)}, {hs_ranges(v)})" for k, v in entries
    )
    return f"{name} :: {ty}\n{name} =\n  [ {body}\n  ]"


def decode_import(decoders):
    if not decoders:
        return ""
    names = ",\n    ".join(sorted(decoders))
    return (
        "import Text.Regex.Pike.Unicode.Tables.Decode\n"
        f"  ( {names}\n"
        "  )\n"
    )


def module_header(mod, purpose, exports, uses_text=True, decoders=("decodePairs",)):
    exp = ",\n    ".join(exports)
    text_import = "import qualified Data.Text as T\n" if uses_text else ""
    return (
        f"-- | {purpose}\n"
        f"--\n"
        f"-- Generated by @scripts/gen_unicode.py@ from UCD 16.0.0 files\n"
        f"-- (see @scripts/fetch_ucd.py@ for pinned checksums). Do not edit.\n"
        f"{{-# OPTIONS_GHC -O0 #-}}\n"
        f"module {mod}\n  ( {exp}\n  ) where\n\n"
        f"import Data.Word (Word32)\n"
        f"{text_import}"
        f"{decode_import(decoders)}"
    )


def write_module(filename, text):
    os.makedirs(OUT, exist_ok=True)
    path = os.path.join(OUT, filename)
    with open(path, "w", encoding="utf-8") as fh:
        fh.write(text)
    print(f"wrote {path} ({len(text)} bytes)")


# ---------------------------------------------------------------- Core

def gen_core():
    gc = collect_ranges(
        (ud_field(cp, 2), cp, cp) for cp in range(MAXCP + 1) if ud_field(cp, 2)
    )
    assigned = merge_ranges([(cp, cp) for cp in UD])
    gc["Cn"] = complement(assigned)
    gc_long = sorted(
        {canon_value("gc", k): v for k, v in gc.items()}.items(), key=lambda kv: kv[0]
    )
    scripts = collect_ranges(
        (f[1], lo, hi) for lo, hi, f in parse_property_file("Scripts.txt")
    )
    scripts_long = sorted(
        {canon_value("sc", k): v for k, v in scripts.items()}.items(),
        key=lambda kv: kv[0],
    )
    script_ext = {}
    for lo, hi, f in parse_property_file("ScriptExtensions.txt"):
        for v in f[1].split():
            script_ext.setdefault(canon_value("sc", v), []).append((lo, hi))
    script_ext_entries = sorted(
        ((k, merge_ranges(v)) for k, v in script_ext.items()), key=lambda kv: kv[0]
    )
    ages = collect_ranges(
        (f[1], lo, hi) for lo, hi, f in parse_property_file("DerivedAge.txt")
    )
    blocks = {}
    for fields in data_lines(read("Blocks.txt")):
        lo, hi = parse_range(fields[0])
        blocks[fields[1]] = [(lo, hi)]
    parts = [
        module_header(
            "Text.Regex.Pike.Unicode.Tables.Core",
            "General category, script, age, and block tables.",
            [
                "gcTables",
                "gcLongTables",
                "scriptTables",
                "scriptLongTables",
                "scriptExtTables",
                "ageTables",
                "blockTables",
                "wordCharRanges",
                "digitRanges",
                "spaceRanges",
            ],
        ),
        hs_table("gcTables", sorted(gc.items())),
        hs_table("gcLongTables", gc_long),
        hs_table("scriptTables", sorted(scripts.items())),
        hs_table("scriptLongTables", scripts_long),
        hs_table("scriptExtTables", script_ext_entries),
        hs_table("ageTables", sorted(ages.items())),
        hs_table("blockTables", sorted(blocks.items())),
    ]
    alpha = collect_ranges(
        ("A", lo, hi)
        for lo, hi, f in parse_property_file("DerivedCoreProperties.txt")
        if f[1] == "Alphabetic"
    )["A"]
    marks = merge_ranges(gc.get("Mn", []) + gc.get("Mc", []) + gc.get("Me", []))
    pc = gc.get("Pc", [])
    jc = collect_ranges(
        ("J", lo, hi)
        for lo, hi, f in parse_property_file("PropList.txt")
        if f[1] == "Join_Control"
    ).get("J", [])
    nd = gc.get("Nd", [])
    word = merge_ranges(alpha + marks + nd + pc + jc)
    space = collect_ranges(
        ("S", lo, hi)
        for lo, hi, f in parse_property_file("PropList.txt")
        if f[1] == "White_Space"
    ).get("S", [])
    parts.append(f"wordCharRanges :: [(Word32, Word32)]\nwordCharRanges = {hs_ranges(word)}")
    parts.append(f"digitRanges :: [(Word32, Word32)]\ndigitRanges = {hs_ranges(nd)}")
    parts.append(f"spaceRanges :: [(Word32, Word32)]\nspaceRanges = {hs_ranges(space)}")
    write_module("Core.hs", "\n\n".join(parts) + "\n")
    return gc


# ---------------------------------------------------------------- Properties

def enum_from_file(fname, prop_short, value_index=1):
    return collect_ranges(
        (canon_value(prop_short, f[value_index]), lo, hi)
        for lo, hi, f in parse_property_file(fname)
        if len(f) > value_index
    )


def gen_properties(gc):
    enumerated = {}
    enumerated["General_Category"] = {canon_value("gc", k): v for k, v in gc.items()}
    enumerated["Script"] = enum_from_file("Scripts.txt", "sc")
    scx = {}
    for lo, hi, f in parse_property_file("ScriptExtensions.txt"):
        for v in f[1].split():
            scx.setdefault(canon_value("sc", v), []).append((lo, hi))
    enumerated["Script_Extensions"] = {k: merge_ranges(v) for k, v in scx.items()}
    # Script_Extensions defaults to the Script value for code
    # points the file does not list.
    scx_listed = merge_ranges([r for v in scx.values() for r in v])
    for value, rs in enumerated["Script"].items():
        extra = subtract(rs, scx_listed)
        if extra:
            cur = enumerated["Script_Extensions"].get(value, [])
            enumerated["Script_Extensions"][value] = merge_ranges(cur + extra)
    enumerated["Age"] = collect_ranges(
        (f[1], lo, hi) for lo, hi, f in parse_property_file("DerivedAge.txt")
    )
    blocks = {}
    for fields in data_lines(read("Blocks.txt")):
        lo, hi = parse_range(fields[0])
        blocks[fields[1]] = [(lo, hi)]
    enumerated["Block"] = blocks
    enumerated["Line_Break"] = enum_from_file("LineBreak.txt", "lb")
    enumerated["Word_Break"] = enum_from_file("auxiliary/WordBreakProperty.txt", "wb")
    enumerated["Grapheme_Cluster_Break"] = enum_from_file(
        "auxiliary/GraphemeBreakProperty.txt", "GCB"
    )
    enumerated["Sentence_Break"] = enum_from_file(
        "auxiliary/SentenceBreakProperty.txt", "SB"
    )
    enumerated["East_Asian_Width"] = enum_from_file("EastAsianWidth.txt", "ea")
    enumerated["Bidi_Class"] = enum_from_file(
        "extracted/DerivedBidiClass.txt", "bc"
    )
    jt, jg = {}, {}
    for line in read("ArabicShaping.txt").splitlines():
        line = line.split("#", 1)[0].strip()
        if not line:
            continue
        f = [x.strip() for x in line.split(";")]
        if len(f) < 4:
            continue
        cp = int(f[0], 16)
        jt.setdefault(canon_value("jt", f[2]), []).append((cp, cp))
        jg.setdefault(f[3], []).append((cp, cp))
    enumerated["Joining_Type"] = {k: merge_ranges(v) for k, v in jt.items()}
    enumerated["Joining_Group"] = {k: merge_ranges(v) for k, v in jg.items()}
    enumerated["Hangul_Syllable_Type"] = enum_from_file("HangulSyllableType.txt", "hst")
    nt = {}
    for cp in range(MAXCP + 1):
        if ud_field(cp, 6):
            nt.setdefault("Decimal", []).append((cp, cp))
        elif ud_field(cp, 7):
            nt.setdefault("Digit", []).append((cp, cp))
        elif ud_field(cp, 8):
            nt.setdefault("Numeric", []).append((cp, cp))
    enumerated["Numeric_Type"] = {k: merge_ranges(v) for k, v in nt.items()}
    dt = {}
    for cp in range(MAXCP + 1):
        decomp = ud_field(cp, 5)
        if not decomp:
            continue
        m = re.match(r"<(\w+)>", decomp)
        tag = m.group(1) if m else "Can"
        dt.setdefault(canon_value("dt", tag), []).append((cp, cp))
    enumerated["Decomposition_Type"] = {k: merge_ranges(v) for k, v in dt.items()}
    ccc = {}
    for cp in range(MAXCP + 1):
        v = ud_field(cp, 3)
        if v and v != "0":
            ccc.setdefault(canon_value("ccc", v), []).append((cp, cp))
    enumerated["Canonical_Combining_Class"] = {k: merge_ranges(v) for k, v in ccc.items()}
    bpt = {}
    for lo, hi, f in parse_property_file("BidiBrackets.txt"):
        bpt.setdefault(canon_value("bpt", f[2]), []).append((lo, hi))
    enumerated["Bidi_Paired_Bracket_Type"] = {k: merge_ranges(v) for k, v in bpt.items()}
    enumerated["Indic_Syllabic_Category"] = enum_from_file(
        "IndicSyllabicCategory.txt", "InSC"
    )
    enumerated["Indic_Positional_Category"] = enum_from_file(
        "IndicPositionalCategory.txt", "InPC"
    )
    incb = {}
    for lo, hi, f in parse_property_file("DerivedCoreProperties.txt"):
        if f[1] in ("InCB", "Indic_Conjunct_Break") and len(f) > 2:
            incb.setdefault(f[2], []).append((lo, hi))
    enumerated["Indic_Conjunct_Break"] = {k: merge_ranges(v) for k, v in incb.items()}
    for prop in ["NFC_QC", "NFD_QC", "NFKC_QC", "NFKD_QC"]:
        vals = {}
        for lo, hi, f in parse_property_file("DerivedNormalizationProps.txt"):
            if f[1] == prop and len(f) > 2:
                vals.setdefault(f[2], []).append((lo, hi))
        merged = {k: merge_ranges(v) for k, v in vals.items()}
        used = merge_ranges([r for v in merged.values() for r in v])
        merged["Y"] = complement(used)
        enumerated[PALIAS.get(prop, prop)] = merged

    # Complete every enumerated property with its UCD @missing
    # default value, so each code point has exactly one value.
    defaults = {
        "Script": "Unknown",
        "Age": canon_value("age", "NA"),
        "Block": "No_Block",
        "Line_Break": canon_value("lb", "XX"),
        "Word_Break": "Other",
        "Grapheme_Cluster_Break": "Other",
        "Sentence_Break": "Other",
        "East_Asian_Width": canon_value("ea", "N"),
        "Joining_Type": canon_value("jt", "U"),
        "Joining_Group": "No_Joining_Group",
        "Hangul_Syllable_Type": canon_value("hst", "NA"),
        "Numeric_Type": "None",
        "Decomposition_Type": canon_value("dt", "None"),
        "Canonical_Combining_Class": canon_value("ccc", "0"),
        "Bidi_Paired_Bracket_Type": canon_value("bpt", "n"),
        "Indic_Syllabic_Category": "Other",
        "Indic_Positional_Category": canon_value("InPC", "NA"),
        "Indic_Conjunct_Break": "None",
    }
    for prop, default_value in defaults.items():
        table = enumerated[prop]
        used = merge_ranges([r for v in table.values() for r in v])
        rest = complement(used)
        if rest:
            cur = table.get(default_value, [])
            table[default_value] = merge_ranges(cur + rest)

    binary = {}
    for fname in [
        "PropList.txt",
        "DerivedCoreProperties.txt",
        "emoji/emoji-data.txt",
        "DerivedNormalizationProps.txt",
    ]:
        for lo, hi, f in parse_property_file(fname):
            if len(f) == 2:
                binary.setdefault(f[1], []).append((lo, hi))
    binary["Bidi_Mirrored"] = merge_ranges(
        [(cp, cp) for cp in range(MAXCP + 1) if ud_field(cp, 9) == "Y"]
    )
    binary = {k: merge_ranges(v) for k, v in binary.items()}

    prop_short = {}
    for short, long in PALIAS.items():
        prop_short.setdefault(long, short)
    valias_entries = []
    for prop in sorted(enumerated):
        short = prop_short.get(prop)
        # Script_Extensions takes the Script value aliases;
        # PropertyValueAliases.txt has no scx section.
        if prop == "Script_Extensions":
            short = "sc"
        m = VALIAS.get(short, {}) if short else {}
        valias_entries.append((prop, sorted(m.items())))

    def hs_enum(name, table):
        rows = []
        for prop in sorted(table):
            vals = sorted(table[prop].items())
            inner = ",".join(f"({hs_text(k)}, {hs_ranges(v)})" for k, v in vals)
            rows.append(f"({hs_text(prop)}, [{inner}])")
        body = ",\n    ".join(rows)
        return (
            f"{name} :: [(T.Text, [(T.Text, [(Word32, Word32)])])]\n"
            f"{name} =\n  [ {body}\n  ]"
        )

    def hs_valias(name, entries):
        rows = []
        for prop, m in entries:
            inner = ",".join(f"({hs_text(k)}, {hs_text(v)})" for k, v in m)
            rows.append(f"({hs_text(prop)}, [{inner}])")
        body = ",\n    ".join(rows)
        return (
            f"{name} :: [(T.Text, [(T.Text, T.Text)])]\n"
            f"{name} =\n  [ {body}\n  ]"
        )

    def hs_aliases(name, m):
        inner = ",".join(f"({hs_text(k)}, {hs_text(v)})" for k, v in sorted(m.items()))
        return f"{name} :: [(T.Text, T.Text)]\n{name} = [{inner}]"

    parts = [
        module_header(
            "Text.Regex.Pike.Unicode.Tables.Properties",
            "Enumerated and binary Unicode property tables with aliases.",
            [
                "enumeratedProperties",
                "binaryProperties",
                "propertyAliases",
                "propertyValueAliases",
            ],
        ),
        hs_enum("enumeratedProperties", enumerated),
        hs_table("binaryProperties", sorted(binary.items())),
        hs_aliases("propertyAliases", PALIAS),
        hs_valias("propertyValueAliases", valias_entries),
    ]
    write_module("Properties.hs", "\n\n".join(parts) + "\n")
    print(f"enumerated: {len(enumerated)} props, binary: {len(binary)} props")
    return enumerated, binary


# ---------------------------------------------------------------- Folding

def gen_folding():
    simple = {}
    full = {}
    for fields in data_lines(read("CaseFolding.txt")):
        cp = int(fields[0], 16)
        status = fields[1]
        target = [int(x, 16) for x in fields[2].split()]
        if status in ("C", "S"):
            simple[cp] = target[0]
        if status in ("C", "F"):
            full[cp] = target
    fold_pairs = sorted(simple.items())
    full_list = sorted((k, v) for k, v in full.items() if v != [k])
    parts = [
        module_header(
            "Text.Regex.Pike.Unicode.Tables.Folding",
            "Simple (C+S) and full (C+F) case folding mappings.",
            ["foldPairs", "fullFoldList"],
            uses_text=False,
            decoders=["decodePairs", "decodeWordLists"],
        ),
        f"foldPairs :: [(Word32, Word32)]\nfoldPairs = {hs_pairs(fold_pairs)}",
        f"fullFoldList :: [(Word32, [Word32])]\nfullFoldList = {hs_word_lists(full_list)}",
    ]
    write_module("Folding.hs", "\n\n".join(parts) + "\n")
    print(f"foldPairs: {len(fold_pairs)}, fullFold: {len(full_list)}")


# ---------------------------------------------------------------- Decomposition

def gen_decomposition():
    decomp = {}
    compat = {}
    ccc = {}
    for cp in range(MAXCP + 1):
        d = ud_field(cp, 5)
        if d:
            if d.startswith("<"):
                compat[cp] = [int(x, 16) for x in d.split(">", 1)[1].split()]
            else:
                decomp[cp] = [int(x, 16) for x in d.split()]
        v = ud_field(cp, 3)
        if v and v != "0":
            ccc[cp] = int(v)
    # canonical composition pairs: length-2 canonical decompositions
    # whose composite is not Full_Composition_Exclusion
    excluded = set()
    for lo, hi, f in parse_property_file("DerivedNormalizationProps.txt"):
        if f[1] == "Full_Composition_Exclusion":
            excluded.update(range(lo, hi + 1))
    compositions = sorted(
        (v[0], v[1], cp)
        for cp, v in decomp.items()
        if len(v) == 2 and cp not in excluded
    )
    parts = [
        module_header(
            "Text.Regex.Pike.Unicode.Tables.Decomposition",
            "Canonical decomposition (immediate) and combining class.",
            ["decompList", "compatDecompList", "compositionList", "cccList"],
            uses_text=False,
            decoders=["decodePairs", "decodeTriples", "decodeWordLists"],
        ),
        f"decompList :: [(Word32, [Word32])]\ndecompList = {hs_word_lists(sorted(decomp.items()))}",
        f"compatDecompList :: [(Word32, [Word32])]\ncompatDecompList = {hs_word_lists(sorted(compat.items()))}",
        f"compositionList :: [(Word32, Word32, Word32)]\ncompositionList = {hs_triples_packed(compositions)}",
        f"cccList :: [(Word32, Word32)]\ncccList = {hs_pairs(sorted(ccc.items()))}",
    ]
    write_module("Decomposition.hs", "\n\n".join(parts) + "\n")
    print(f"decomp: {len(decomp)}, compat: {len(compat)}, compositions: {len(compositions)}, ccc: {len(ccc)}")


# ---------------------------------------------------------------- Segmentation

def gen_segmentation(enumerated):
    def triples(prop):
        vals = sorted(enumerated[prop].items())
        names = [k for k, _ in vals]
        trips = []
        for i, (_, rs) in enumerate(vals):
            for lo, hi in rs:
                trips.append((lo, hi, i))
        trips.sort()
        return names, trips

    def hs_triples(name, prop):
        names, trips = triples(prop)
        names_s = ",".join(hs_text(n) for n in names)
        return (
            f"{name}Values :: [T.Text]\n{name}Values = [{names_s}]\n\n"
            f"{name}Triples :: [(Word32, Word32, Word32)]\n{name}Triples = {hs_triples_packed(trips)}"
        )

    ext_pict = collect_ranges(
        ("E", lo, hi)
        for lo, hi, f in parse_property_file("emoji/emoji-data.txt")
        if f[1] == "Extended_Pictographic"
    )["E"]
    parts = [
        module_header(
            "Text.Regex.Pike.Unicode.Tables.Segmentation",
            "Segmentation property value maps (GCB, WB, SB, InCB).",
            [
                "gcbValues",
                "gcbTriples",
                "wbValues",
                "wbTriples",
                "sbValues",
                "sbTriples",
                "incbValues",
                "incbTriples",
                "extendedPictographicRanges",
            ],
            decoders=["decodePairs", "decodeTriples"],
        ),
        hs_triples("gcb", "Grapheme_Cluster_Break"),
        hs_triples("wb", "Word_Break"),
        hs_triples("sb", "Sentence_Break"),
        hs_triples("incb", "Indic_Conjunct_Break"),
        f"extendedPictographicRanges :: [(Word32, Word32)]\nextendedPictographicRanges = {hs_ranges(ext_pict)}",
    ]
    write_module("Segmentation.hs", "\n\n".join(parts) + "\n")


# ---------------------------------------------------------------- Names

def loose_key(name):
    return "".join(ch for ch in name.upper() if ch not in " -_")


def hyphen_key(name):
    return "".join(ch for ch in name.upper() if ch not in " _")


def gen_names():
    names = {}
    computed = []
    for lo, hi, marker in UD_RANGES:
        m = marker.strip("<>").replace(", First", "").upper()
        if "CJK IDEOGRAPH" in m:
            computed.append((lo, hi, "CJK UNIFIED IDEOGRAPH-"))
        elif "TANGUT IDEOGRAPH" in m:
            computed.append((lo, hi, "TANGUT IDEOGRAPH-"))
        elif "HANGUL SYLLABLE" in m or "PRIVATE USE" in m or "SURROGATE" in m:
            pass  # Hangul algorithmic; private-use/surrogate use label tags
        else:
            print(f"warning: unhandled name range {marker} {lo:X}..{hi:X}", file=sys.stderr)
    for cp, row in UD.items():
        name = row[1]
        if name.startswith("<"):
            continue
        names[cp] = name
    aliases = []
    for fields in data_lines(read("NameAliases.txt")):
        aliases.append((fields[1], int(fields[0], 16)))
    index = {}
    for cp, name in names.items():
        index.setdefault(loose_key(name), []).append(cp)
    for alias, cp in aliases:
        index.setdefault(loose_key(alias), []).append(cp)
    collisions = {k: v for k, v in index.items() if len(set(v)) > 1}
    print(f"name index keys: {len(index)}, collisions: {len(collisions)}")
    for k, v in sorted(collisions.items()):
        print(f"  collision {k}: {[hex(x) for x in sorted(set(v))]}")
    hyphen_index = {}
    colliding_cps = {cp for v in collisions.values() for cp in v}
    for cp in colliding_cps:
        if cp in names:
            hyphen_index[hyphen_key(names[cp])] = cp
    for alias, cp in aliases:
        if cp in colliding_cps:
            hyphen_index[hyphen_key(alias)] = cp

    def pack(entries):
        blob = "".join(k for k, _ in entries)
        offsets = []
        pos = 0
        for k, _ in entries:
            offsets.append(pos)
            pos += len(k)
        offsets.append(pos)
        return blob, offsets, [cp for _, cp in entries]

    key_entries = sorted((k, cp) for k, cps in index.items() for cp in sorted(set(cps)))
    blob, offsets, cps = pack(key_entries)
    h_blob, h_offsets, h_cps = pack(sorted(hyphen_index.items()))
    cp_entries = sorted(names.items())
    cp_blob = "".join(n for _, n in cp_entries)
    cp_offsets = []
    pos = 0
    for _, n in cp_entries:
        cp_offsets.append(pos)
        pos += len(n)
    cp_offsets.append(pos)
    sequences = []
    for fields in data_lines(read("NamedSequences.txt")):
        seq = [int(x, 16) for x in fields[1].split()]
        sequences.append((loose_key(fields[0]), seq))
    sequences.sort()

    def hs_blob(name, blob):
        chunks = [blob[i : i + 4000] for i in range(0, len(blob), 4000)] or [""]
        body = " <>\n    ".join(hs_text(c) for c in chunks)
        return f"{name} :: T.Text\n{name} = {body}"

    def hs_ints(name, vals):
        return f"{name} :: [Int]\n{name} = decodeInts {packed_words(vals)}"

    def hs_cps(name, vals):
        return f"{name} :: [Word32]\n{name} = decodeWords {packed_words(vals)}"

    seq_s = ",".join(
        f"({hs_text(k)},decodeWords {packed_words(seq)})"
        for k, seq in sequences
    )
    alias_s = ",".join(
        f"(0x{cp:X},{hs_text(a)})" for a, cp in sorted(aliases, key=lambda x: x[1])
    )
    comp_s = ",".join(f"(0x{lo:X},0x{hi:X},{hs_text(p)})" for lo, hi, p in sorted(computed))
    parts = [
        module_header(
            "Text.Regex.Pike.Unicode.Tables.Names",
            "Packed character name and alias indexes (loose keys).",
            [
                "nameKeyBlob",
                "nameKeyOffsets",
                "nameKeyCps",
                "hyphenKeyBlob",
                "hyphenKeyOffsets",
                "hyphenKeyCps",
                "cpNameBlob",
                "cpNameOffsets",
                "cpNameCps",
                "namedSequences",
                "computedNameRanges",
                "nameAliasList",
            ],
            decoders=["decodeInts", "decodeWords"],
        ),
        hs_blob("nameKeyBlob", blob),
        hs_ints("nameKeyOffsets", offsets),
        hs_cps("nameKeyCps", cps),
        hs_blob("hyphenKeyBlob", h_blob),
        hs_ints("hyphenKeyOffsets", h_offsets),
        hs_cps("hyphenKeyCps", h_cps),
        hs_blob("cpNameBlob", cp_blob),
        hs_ints("cpNameOffsets", cp_offsets),
        hs_cps("cpNameCps", [cp for cp, _ in cp_entries]),
        f"namedSequences :: [(T.Text, [Word32])]\nnamedSequences = [{seq_s}]",
        f"computedNameRanges :: [(Word32, Word32, T.Text)]\ncomputedNameRanges = [{comp_s}]",
        f"nameAliasList :: [(Word32, T.Text)]\nnameAliasList = [{alias_s}]",
    ]
    write_module("Names.hs", "\n\n".join(parts) + "\n")
    print(f"names: {len(names)}, aliases: {len(aliases)}, sequences: {len(sequences)}, computed: {len(computed)}")


# ---------------------------------------------------------------- Mappings

def gen_mappings():
    simple_lower, simple_upper, simple_title = {}, {}, {}
    for cp in range(MAXCP + 1):
        if ud_field(cp, 13):
            simple_lower[cp] = int(ud_field(cp, 13), 16)
        if ud_field(cp, 12):
            simple_upper[cp] = int(ud_field(cp, 12), 16)
        if ud_field(cp, 14):
            simple_title[cp] = int(ud_field(cp, 14), 16)
    full_lower = {k: [v] for k, v in simple_lower.items()}
    full_upper = {k: [v] for k, v in simple_upper.items()}
    full_title = {k: [v] for k, v in simple_title.items()}
    for fields in data_lines(read("SpecialCasing.txt")):
        if len(fields) < 5 or fields[4]:
            continue
        cp = int(fields[0], 16)
        lower = [int(x, 16) for x in fields[1].split()] if fields[1] else [cp]
        title = [int(x, 16) for x in fields[2].split()] if fields[2] else [cp]
        upper = [int(x, 16) for x in fields[3].split()] if fields[3] else [cp]
        if lower != [cp]:
            full_lower[cp] = lower
        if upper != [cp]:
            full_upper[cp] = upper
        if title != [cp]:
            full_title[cp] = title
    glyph = {}
    for lo, hi, f in parse_property_file("BidiMirroring.txt"):
        glyph[lo] = int(f[1], 16)
    bracket = {}
    for lo, hi, f in parse_property_file("BidiBrackets.txt"):
        bracket[lo] = int(f[1], 16)
    numeric = {}
    numeric_str = {}
    for cp in range(MAXCP + 1):
        v = ud_field(cp, 8)
        if v:
            if "/" in v:
                a, b = v.split("/")
                numeric[cp] = Fraction(int(a), int(b))
            else:
                numeric[cp] = Fraction(v)
            numeric_str[cp] = v

    def hs_map(name, m):
        return f"{name} :: [(Word32, [Word32])]\n{name} = {hs_word_lists(sorted(m.items()))}"

    def hs_smap(name, m):
        return f"{name} :: [(Word32, Word32)]\n{name} = {hs_pairs(sorted(m.items()))}"

    num_flat = [
        x
        for cp, fr in sorted(numeric.items())
        for x in (cp, fr.numerator, fr.denominator)
    ]
    num_s = f"decodeIntTriples {packed_words(num_flat)}"
    nums_s = ",".join(f"(0x{cp:X},{hs_text(v)})" for cp, v in sorted(numeric_str.items()))
    parts = [
        module_header(
            "Text.Regex.Pike.Unicode.Tables.Mappings",
            "Case mappings, numeric values, and bidi glyph tables.",
            [
                "lowerFullList",
                "upperFullList",
                "titleFullList",
                "simpleLowerList",
                "simpleUpperList",
                "simpleTitleList",
                "bidiMirroringGlyphList",
                "bidiPairedBracketList",
                "numericValueList",
                "numericValueStringList",
            ],
            decoders=["decodeIntTriples", "decodePairs", "decodeWordLists"],
        ),
        hs_map("lowerFullList", full_lower),
        hs_map("upperFullList", full_upper),
        hs_map("titleFullList", full_title),
        hs_smap("simpleLowerList", simple_lower),
        hs_smap("simpleUpperList", simple_upper),
        hs_smap("simpleTitleList", simple_title),
        hs_smap("bidiMirroringGlyphList", glyph),
        hs_smap("bidiPairedBracketList", bracket),
        f"numericValueList :: [(Word32, Integer, Integer)]\nnumericValueList = {num_s}",
        f"numericValueStringList :: [(Word32, T.Text)]\nnumericValueStringList = [{nums_s}]",
    ]
    write_module("Mappings.hs", "\n\n".join(parts) + "\n")
    print(f"mappings: lower {len(full_lower)}, numeric {len(numeric)}")


def main():
    gc = gen_core()
    enumerated, _binary = gen_properties(gc)
    gen_folding()
    gen_decomposition()
    gen_segmentation(enumerated)
    gen_names()
    gen_mappings()
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
