unit module EvalBlockFileFixture;

use MONKEY-SEE-NO-EVAL;

# Compiles `$code` with an EVAL that runs inside this module.
sub eval-here(Str $code, *%adverbs) is export { EVAL $code, |%adverbs }

sub own-block() is export { -> { 1 } }
