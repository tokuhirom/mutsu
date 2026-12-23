#!/usr/bin/env raku
# Prints the signature of the dispatcher (`proto`) of each of Rakudo's core
# routines, sorted by name: what decides that `chars 1, 2` can never work
# (#23218). Tab-separated, one routine per line:
#
#   name<TAB>signature
#
# `signature` is `Signature.raku` as Rakudo prints it. An operator's routine
# is left out. Regenerate with
#
#   raku scripts/gen-rakudo-protos.raku > crates/mutsu-core/src/rakudo_data/rakudo_protos.txt
#
# whenever the vendored Rakudo moves.

for CORE::.keys.grep(*.starts-with('&')).map(*.substr(1)).sort -> $name {
    next if $name.contains(':');
    my $r = CORE::{"&$name"};
    next unless $r ~~ Routine && $r.is_dispatcher;
    say "$name\t{$r.signature.raku.subst(/\s+/, ' ', :g)}";
}
