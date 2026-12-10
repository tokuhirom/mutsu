# One bracket-pair table, rakudo's

mutsu had two tables of Unicode delimiter pairs. Quotes used one, and
embedded comments and regex delimiters used a much shorter one. Neither had
rakudo's mathematical pairs. `` #`≪ ... ≫ `` was therefore "Opening bracket
required for #` comment", and `q≪a≫`, `q≤c≥`, `q∈b∋` did not parse.

Both lookups now read one table, which is rakudo's own list (the `$brackets`
string of NQP's `HLL::Grammar`, 197 pairs, in its order). rakudo normalizes
its source to NFC, so its `〈 U+2329` is stored as `U+3008`. mutsu reads
source unnormalized and lists both.

App::MoarVM::ConfprogCompiler, from the REA-only sweep (#20342), writes an
embedded comment between `≪ ≫`. It now gets past that line. It still does not
load, because it imports `MASTOps:from<NQP>`, MoarVM's own bytecode
assembler.
