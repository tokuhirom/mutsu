# Cheaper user-infix gate and qualified-name check

Two costs that showed up across a 40-dist ecosystem profile set
(`scripts/cross-profile.py`) are gone:

- Once a program (or a module it loads) declares any infix operator, every
  arithmetic op probes the user-declared-operator table. That table hashed
  its keys with SipHash; it now uses the Fx hash the rest of the runtime uses.
- `is_qualified_str` (does a name carry a `::` qualifier?) looked the name up
  in the symbol table to read a memoized flag. It now scans the text, one
  `memchr` pass for the common name without a `:`.

Every one of the 40 files ran fewer instructions; the geometric mean is
-0.87%, with Uxmal t/build-order -8.4%, Math::NumberTheory t/21 -7.5% and
EC t/secp256k1 -3.7%.
