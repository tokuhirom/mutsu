# Faster grapheme-cluster checks in regex scans

Regex and grammar scans ask, at each candidate position, whether the next
character extends the current grapheme cluster. That question now answers
codepoints below U+0300 without a table lookup, and remembers recent answers
in a small per-thread table. On the Armenian number-word benchmark from
Anton's application benchmarks this removes about 2.8% of the instructions.
