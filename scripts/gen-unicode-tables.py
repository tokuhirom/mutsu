#!/usr/bin/env python3
"""Regenerate the Unicode tables that no test regenerates from the UCD.

Usage: scripts/gen-unicode-tables.py [VERSION] [UCD_DIR]

Fetches the files of the given Unicode VERSION (default 18.0.0), or reads them
from UCD_DIR (all in that one directory), and rewrites in place:

- crates/mutsu-core/src/builtins/unicode_blocks.rs: the ranges, names and value names (the code
  around them is kept);
- crates/mutsu-core/src/builtins/uniprop/age_table.rs: the names and ranges of `Age`;
- crates/mutsu-core/src/builtins/uniprop/value_aliases.rs: the names of the property values;
- crates/mutsu-core/src/builtins/uniprop/binary_tables.rs: the binary properties
  that `binary_props.rs` does not derive from others;
- crates/mutsu-core/src/builtins/uniprop/*_table.rs of the enumerated properties
  (`value_tables` lists them);
- crates/mutsu-syntax/src/ucd/numval_table.rs: adds the values of the letters and
  other numbers VERSION added;
- crates/mutsu-syntax/src/ucd/data/NewNames-VERSION.txt: the names of the
  characters VERSION added, for `unicode_name_gen` (the `unicode_names2` crate
  it reads the other names from is one version behind).

Run `cargo fmt --all` afterwards. General_Category and Script have generators of
their own (`gc_gen`, `unicode_script_gen`), and so have the grapheme breaks
(gen-grapheme-break-data.py) and Indic_Syllabic_Category (gen-insc-table.raku).
"""
import pathlib
import re
import sys
import urllib.request

ROOT = pathlib.Path(__file__).resolve().parent.parent
version = sys.argv[1] if len(sys.argv) > 1 else "18.0.0"
ucd_dir = pathlib.Path(sys.argv[2]) if len(sys.argv) > 2 else None


def fetch(name):
    if ucd_dir:
        return (ucd_dir / name.rsplit("/", 1)[-1]).read_text(encoding="utf-8")
    url = f"https://www.unicode.org/Public/{version}/ucd/{name}"
    with urllib.request.urlopen(url, timeout=60) as r:
        return r.read().decode("utf-8")


def entries(text):
    """(first field, other fields) of every data line."""
    for line in text.splitlines():
        line = line.split("#", 1)[0].strip()
        if line:
            first, *rest = [f.strip() for f in line.split(";")]
            yield first, rest


def span(field):
    lo, _, hi = field.partition("..")
    return int(lo, 16), int(hi or lo, 16)


def replace_item(src, start, end, body):
    """Put `body` between the line that begins with `start` and the next `end`."""
    i = src.index("\n", src.index("\n" + start) + 1) + 1
    j = src.index("\n" + end, i - 1) + 1
    return src[:i] + body + src[j:]


def packed(strings):
    ends, total = [], 0
    for s in strings:
        total += len(s)
        ends.append(total)
    text = "".join(f'        "{s}",\n' for s in strings)
    return f"    concat!(\n{text}    ),\n    &[{', '.join(map(str, ends))}],\n"


def blocks():
    path = ROOT / "crates/mutsu-core/src/builtins/unicode_blocks.rs"
    src = path.read_text(encoding="utf-8")
    aliases = {}
    for prop, names in entries(fetch("PropertyValueAliases.txt")):
        if prop == "blk":
            aliases[re.sub(r"[\W_]", "", names[1]).lower()] = names
    rows = [(*span(r), names[0]) for r, names in entries(fetch("Blocks.txt"))]
    values, ends = [], []
    for _, _, name in rows:
        own = []
        for alias in aliases[re.sub(r"[\W_]", "", name).lower()]:
            for spelling in (alias, alias.replace("_", "")):
                if spelling not in own:
                    own.append(spelling)
        values += own
        ends.append(len(values))
    src = re.sub(r"\(Unicode [\d.]+,", f"(Unicode {version.rsplit('.', 1)[0]},", src, count=1)
    src = re.sub(r"BLOCK_COUNT: usize = \d+", f"BLOCK_COUNT: usize = {len(rows)}", src)
    src = replace_item(src, "pub static BLOCK_RANGES", "];",
                       "".join(f"    (0x{a:04X}, 0x{b:04X}),\n" for a, b, _ in rows))
    src = replace_item(src, "static BLOCK_NAMES", ");", packed([n for _, _, n in rows]))
    src = replace_item(src, "static VALUE_NAMES", ");", packed(values))
    src = replace_item(src, "static VALUE_NAME_ENDS", "];",
                       "    " + ", ".join(map(str, ends)) + ",\n")
    path.write_text(src, encoding="utf-8")


def ages():
    path = ROOT / "crates/mutsu-core/src/builtins/uniprop/age_table.rs"
    src = path.read_text(encoding="utf-8")
    age = ["Unassigned"] * 0x110000
    for r, (name, *_) in entries(fetch("DerivedAge.txt")):
        lo, hi = span(r)
        age[lo:hi + 1] = [name] * (hi + 1 - lo)
    # MoarVM has no age for the last two noncharacters.
    age[0x10FFFE:] = ["Unassigned"] * 2
    names = sorted(set(age) - {"Unassigned"}, key=lambda v: tuple(map(int, v.split("."))))
    names.append("Unassigned")
    runs, start = [], 0
    for cp in range(1, 0x110001):
        if cp == 0x110000 or age[cp] != age[start]:
            runs.append(f"    (0x{start:X}, 0x{cp - 1:X}, {names.index(age[start])}),\n")
            start = cp
    src = re.sub(r"AGE_NAMES: \[&str; \d+\]", f"AGE_NAMES: [&str; {len(names)}]", src)
    src = replace_item(src, "static AGE_NAMES", "];", "".join(f'    "{n}",\n' for n in names))
    src = replace_item(src, "pub(super) static AGE_RANGES", "];", "".join(runs))
    path.write_text(src, encoding="utf-8")
    return age


def numeric_values(age):
    path = ROOT / "crates/mutsu-syntax/src/ucd/numval_table.rs"
    src = path.read_text(encoding="utf-8")
    table = src[src.index("static TABLE"):].split("\n];", 1)[0]
    listed = {int(cp, 16) for cp in re.findall(r"^    \(0x([0-9A-F]+), ", table, re.M)}
    short = version.rsplit(".", 1)[0]
    rows = []
    for code, fields in entries(fetch("UnicodeData.txt")):
        cp, category, value = int(code, 16), fields[1], fields[7]
        if value and (cp in listed or (category in ("Nl", "No") and age[cp] == short)):
            num, _, den = value.partition("/")
            rows.append(f"    (0x{cp:04X}, {num}, {den or 1}),\n")
    src = re.sub(r"\d+ entries", f"{len(rows)} entries", src, count=1)
    src = replace_item(src, "static TABLE", "];", "".join(rows))
    path.write_text(src, encoding="utf-8")


def new_names(age):
    data = ROOT / "crates/mutsu-syntax/src/ucd/data"
    short = version.rsplit(".", 1)[0]
    lines = [f"# The Name of every character Unicode {version} added, from UnicodeData.txt.",
             "# Ranges (`<..., First>`) are left out: their names are computed.",
             "# Generated by scripts/gen-unicode-tables.py."]
    for code, (name, *_) in entries(fetch("UnicodeData.txt")):
        if age[int(code, 16)] == short and not name.startswith("<"):
            lines.append(f"{code};{name}")
    (data / f"NewNames-{version}.txt").write_text("\n".join(lines) + "\n", encoding="utf-8")


# The properties whose values have names worth looking up, by their short names.
# Block has a table of its own (`blocks`); the `ccc` rows also carry the number.
VALUE_PROPERTIES = {
    "bc": "Bidi_Class",
    "ccc": "Canonical_Combining_Class",
    "dt": "Decomposition_Type",
    "ea": "East_Asian_Width",
    "gc": "General_Category",
    "GCB": "Grapheme_Cluster_Break",
    "hst": "Hangul_Syllable_Type",
    "InCB": "Indic_Conjunct_Break",
    "InSC": "Indic_Syllabic_Category",
    "jg": "Joining_Group",
    "jt": "Joining_Type",
    "lb": "Line_Break",
    "nt": "Numeric_Type",
    "sc": "Script",
    "SB": "Sentence_Break",
    "WB": "Word_Break",
}


def value_aliases():
    values = {prop: [] for prop in VALUE_PROPERTIES}
    for prop, names in entries(fetch("PropertyValueAliases.txt")):
        if prop in values:
            values[prop].append(list(dict.fromkeys(names)))
    lines = [
        "//! The names of the values of the enumerated Unicode properties, from",
        f"//! PropertyValueAliases.txt of Unicode {version}.",
        "//! Generated by scripts/gen-unicode-tables.py.",
        "",
        "/// By the property's long name: every value, as the list of its names.",
        "pub(super) static VALUE_ALIASES: &[(&str, &[&[&str]])] = &[",
    ]
    for prop, rows in values.items():
        lines.append(f'    ("{VALUE_PROPERTIES[prop]}", &[')
        for names in rows:
            quoted = ", ".join(f'"{n}"' for n in names)
            lines.append(f"        &[{quoted}],")
        lines.append("    ]),")
    lines.append("];")
    path = ROOT / "crates/mutsu-core/src/builtins/uniprop/value_aliases.rs"
    path.write_text("\n".join(lines) + "\n", encoding="utf-8")


# The binary properties kept as tables, by the file that lists them. The others
# (`Alphabetic`, `ID_Start`, `Changes_When_Lowercased`, ...) follow from these and
# General_Category by the rules of UAX #44; see `binary_props.rs`.
BINARY_PROPERTIES = {
    "PropList.txt": [
        "ASCII_Hex_Digit", "Bidi_Control", "Dash", "Deprecated", "Diacritic", "Extender",
        "Hex_Digit", "Hyphen", "ID_Compat_Math_Continue", "ID_Compat_Math_Start",
        "IDS_Binary_Operator", "IDS_Trinary_Operator", "IDS_Unary_Operator", "Ideographic",
        "Join_Control", "Logical_Order_Exception", "Modifier_Combining_Mark",
        "Noncharacter_Code_Point", "Other_Alphabetic", "Other_Default_Ignorable_Code_Point",
        "Other_Grapheme_Extend", "Other_ID_Continue", "Other_ID_Start", "Other_Lowercase",
        "Other_Math", "Other_Uppercase", "Pattern_Syntax", "Pattern_White_Space",
        "Prepended_Concatenation_Mark", "Quotation_Mark", "Radical", "Regional_Indicator",
        "Sentence_Terminal", "Soft_Dotted", "Terminal_Punctuation", "Unified_Ideograph",
        "Variation_Selector", "White_Space",
    ],
    "DerivedCoreProperties.txt": ["Grapheme_Link"],
    "extracted/DerivedBinaryProperties.txt": ["Bidi_Mirrored"],
    "emoji/emoji-data.txt": [
        "Emoji", "Emoji_Component", "Emoji_Modifier", "Emoji_Modifier_Base",
        "Emoji_Presentation",
    ],
}


def binary_properties():
    lines = [
        "//! The ranges of the binary Unicode properties that do not follow from others,",
        f"//! of Unicode {version}: `(first, last)`, sorted, adjacent ranges joined.",
        "//! Generated by scripts/gen-unicode-tables.py.",
        "",
        "type Ranges = [(u32, u32)];",
    ]
    for file, wanted in BINARY_PROPERTIES.items():
        ranges = {prop: [] for prop in wanted}
        for field, (prop, *_) in entries(fetch(file)):
            if prop in ranges:
                ranges[prop].append(span(field))
        for prop, spans in ranges.items():
            joined = []
            for lo, hi in sorted(spans):
                if joined and joined[-1][1] + 1 == lo:
                    joined[-1][1] = hi
                else:
                    joined.append([lo, hi])
            rows = "".join(f"    (0x{lo:X}, 0x{hi:X}),\n" for lo, hi in joined)
            lines.append(f"\npub(super) static {prop.upper()}: &Ranges = &[\n{rows}];")
    path = ROOT / "crates/mutsu-core/src/builtins/uniprop/binary_tables.rs"
    path.write_text("\n".join(lines) + "\n", encoding="utf-8")


def value_table(file, prop, prefix, left_out, note, keep=lambda cp: True, field=0):
    """The table of an enumerated property, without the values `left_out`.

    `field` is where `file` has the value, counted after the codepoints."""
    joined = []
    for lo, hi, value in sorted((*span(codes), values[field])
                                for codes, values in entries(fetch(file))
                                if values[field] not in left_out):
        for cp in filter(keep, range(lo, hi + 1)):
            if joined and joined[-1][1] + 1 == cp and joined[-1][2] == value:
                joined[-1][1] = cp
            else:
                joined.append([cp, cp, value])
    names = sorted({value for _, _, value in joined})
    lines = [
        f"//! The {prop} property of Unicode {version}, {note} left out.",
        "//! Generated by scripts/gen-unicode-tables.py.",
        "",
        f"/// The values, indexed by the third field of [`{prefix}_RANGES`].",
        f"pub(super) static {prefix}_NAMES: [&str; {len(names)}] = [",
        *(f'    "{n}",' for n in names),
        "];",
        "",
        "/// `(first, last, value)`, sorted.",
        f"pub(super) static {prefix}_RANGES: &[(u32, u32, u8)] = &[",
        *(f"    (0x{lo:X}, 0x{hi:X}, {names.index(v)})," for lo, hi, v in joined),
        "];",
    ]
    path = ROOT / f"crates/mutsu-core/src/builtins/uniprop/{prefix.lower()}_table.rs"
    path.write_text("\n".join(lines) + "\n", encoding="utf-8")


def value_tables(age):
    # `Extend` follows from other properties.
    value_table("auxiliary/WordBreakProperty.txt", "Word_Break", "WORD_BREAK",
                {"Extend"}, "`Extend` and `Other`")

    # The UCD gives some unassigned codepoints the value of their block; MoarVM does not.
    def assigned(cp):
        return age[cp] != "Unassigned"

    value_table("LineBreak.txt", "Line_Break", "LINE_BREAK",
                {"XX"}, "`XX` and the unassigned codepoints", assigned)
    value_table("EastAsianWidth.txt", "East_Asian_Width", "EAST_ASIAN_WIDTH",
                {"N"}, "`N` and the unassigned codepoints", assigned)
    value_table("extracted/DerivedBidiClass.txt", "Bidi_Class", "BIDI_CLASS",
                {"L"}, "`L` and the unassigned codepoints", assigned)
    value_table("VerticalOrientation.txt", "Vertical_Orientation", "VERTICAL_ORIENTATION",
                {"R"}, "`R` and the unassigned codepoints", assigned)
    value_table("extracted/DerivedDecompositionType.txt", "Decomposition_Type",
                "DECOMPOSITION_TYPE", {"Canonical"}, "`Canonical` and `None`")
    # Not the derived files: MoarVM has the type and the group as ArabicShaping.txt
    # lists them, without the `T` that follows from General_Category.
    value_table("ArabicShaping.txt", "Joining_Type", "JOINING_TYPE", {"U"}, "`U`", field=1)
    value_table("ArabicShaping.txt", "Joining_Group", "JOINING_GROUP",
                {"No_Joining_Group"}, "`No_Joining_Group`", field=2)


blocks()
value_aliases()
binary_properties()
age_table = ages()
value_tables(age_table)
numeric_values(age_table)
new_names(age_table)
