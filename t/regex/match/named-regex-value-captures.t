use v6.d;
use Test;

# A regex matched through its code object (`~~ &r`, `when &r`) sets `$0` and
# `$<name>` as a literal does (Games::TauStation::DateTime), and `$<name>`
# reads the `$/` of the innermost block that has one (CSS::Specification).

plan 17;

{
    my regex r { D (.) $<rest>=[.*] }
    if "Dxyz" ~~ &r {
        isa-ok $0, Match, '$0 of `~~ &r` is a Match';
        is $0, 'x', 'its text';
        isa-ok $<rest>, Match, '$<rest> is a Match';
        is $<rest>, 'yz', 'its text';
        is $/.from, 0, '$/ is the whole match';
    }
    nok "abc" ~~ &r, 'no match';
    is-deeply $/, Nil, '$/ after a failure';

    given "Dxyz" {
        when &r { is "$0|$<rest>", 'x|yz', '`when &r` sets the captures' }
        default { flunk '`when &r` matches' }
    }
    for "Dab" { is "$0|$<rest>", 'a|b', 'postfix `when &r`' when &r }
    given 4 {
        when &r { flunk 'a number does not match' }
        default { pass 'a number does not match' }
    }
}

{
    module Clocks { class Clock {
        my regex num { \d+ }
        my regex when-re { ^ $<rel>=['D']? <num> $ }
        method read(Str $_) {
            when &when-re { ($<rel> // '').Str ~ '/' ~ ~$/ }
            'none'
        }
    } }
    is Clocks::Clock.read('D12'), 'D/D12', '`when &r` in a method of the class that declares r';
    is Clocks::Clock.read('x'), 'none', 'no match falls through';
}

{
    grammar G {
        token TOP  { <item>+ }
        token item { \w [$<mark>=<[!?]>]? <occ>* }
        token occ  { '+' [$<tail>='-']? }
    }
    class A {
        method item($/) {
            my @seen;
            for @<occ> -> $/ {
                @seen.push: $<tail> ?? 'tail' !! 'none';
                @seen.push: 'outer' if $<mark>;
                @seen.push: ~$<tail> if $<tail>;
            }
            make @seen.join(',') ~ '|' ~ ($<mark> // '');
        }
    }
    my $m = G.parse('a!++-', :actions(A));
    is $m<item>[0].made, 'none,tail,-|!', '$<name> reads the `$/` of the loop, and the method\'s after it';
}

{
    'ab' ~~ / $<x>=. $<y>=. /;
    my $outer = $/;
    sub inner($/) {
        my @r = ~$<x>;
        given ('ef' ~~ / $<z>=(.) $<x>=. /) -> $/ { @r.push: $<x> ~ $<z> ~ ($<y> // "-") }
        @r
    }
    is-deeply inner($outer), ['a', 'fe-'], 'nested `$/` parameters';
    is-deeply (-> $/ { ($<x y>».Str) })($outer), ('a', 'b'), 'several names at once';
    my @l = do for $outer, $outer -> $/ { (-> $/ { ~$<y> })($/) ~ $<x> };
    is-deeply @l, ['ba', 'ba'], 'a block in a loop over matches';
    is (map -> $/ { ~$<x> }, $outer).join, 'a', 'map';
}
