#!/usr/bin/env raku
# Prints the signature of each of Rakudo's core routines and operators, sorted
# by name. That of a dispatcher (`proto`) is what decides that `chars 1, 2` can
# never work (#23218); every one is what `&chars.signature`, `.arity` and
# `.count` answer from (#23758). Tab-separated, one routine per line:
#
#   name<TAB>signature[<TAB>only]
#
# `signature` is `Signature.raku` as Rakudo prints it; `only` marks a routine
# that has no `proto`. Regenerate with
#
#   raku scripts/gen-rakudo-protos.raku > crates/mutsu-core/src/rakudo_data/rakudo_protos.txt
#
# whenever the vendored Rakudo moves.

for CORE::.keys.grep(*.starts-with('&')).map(*.substr(1)).sort -> $name {
    my $r = CORE::{"&$name"};
    next unless $r ~~ Routine;
    # A trait or a term is called by its syntax, and never by `&name`.
    next if $name.contains(':') && $name !~~ /^ [in | pre | post | circum | postcircum] 'fix:' /;
    say "$name\t{$r.signature.raku.subst(/\s+/, ' ', :g)}{"\tonly" unless $r.is_dispatcher}";
}
