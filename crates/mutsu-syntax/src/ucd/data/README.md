# Unicode 18 property sources

These files are the unmodified Unicode Character Database 18.0.0 releases:

| File | Source | SHA-256 |
| --- | --- | --- |
| `DerivedGeneralCategory-18.0.0.txt` | `https://www.unicode.org/Public/18.0.0/ucd/extracted/DerivedGeneralCategory.txt` | `d6b151d2d40ee9b1876d26f417980f45ffae47b6055ccf7203cb31f07a030f94` |
| `Scripts-18.0.0.txt` | `https://www.unicode.org/Public/18.0.0/ucd/Scripts.txt` | `0071fd81b6aeae25f6e8bce8efec3066a6476a91b49bdb2f52dc76e817862a6a` |

Their copyright and license notices are retained in each file. `gc_gen` and
`unicode_script_gen` generate the compiled lookup tables from these sources.

`NewNames-18.0.0.txt` holds the names of the characters Unicode 18 added, taken
from `UnicodeData.txt` by `scripts/gen-unicode-tables.py`. `unicode_name_gen`
reads it because the `unicode_names2` crate is at Unicode 17; it can go when the
crate has caught up. The same script writes the block, age and numeric value
tables.
