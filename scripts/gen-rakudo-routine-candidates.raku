#!/usr/bin/env raku
# Prints the candidate signatures of each of Rakudo's core multi subs, sorted
# by name: what "Cannot resolve caller sin(Int:D, :b)" lists (#23758).
# Tab-separated, one routine per line:
#
#   name<TAB>signature<TAB>signature...
#
# A `signature` is `Signature.gist` as Rakudo prints it. An operator's routine
# is left out, and so is one whose `proto` has a body of its own: `EVAL` takes
# any named argument there and mostly calls no candidate. Regenerate with
#
#   raku scripts/gen-rakudo-routine-candidates.raku > crates/mutsu-core/src/rakudo_data/rakudo_routine_candidates.txt
#
# whenever the vendored Rakudo moves.

for CORE::.keys.grep(*.starts-with('&')).map(*.substr(1)).sort -> $name {
    next if $name.contains(':');
    my $r = CORE::{"&$name"};
    next unless $r ~~ Routine && $r.is_dispatcher && $r.onlystar;
    say ($name, |$r.candidates.map(*.signature.gist.subst(/\s+/, ' ', :g))).join("\t");
}
