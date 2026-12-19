use Test;

# A `<name>` call site keeps its resolved callee between calls (ADR-22757
# R1). Each case changes what the call resolves to after the site has run,
# and the next call must see the change.

plan 6;

grammar G {
    token TOP { <word>+ % ' ' }
    token word { <alpha>+ }
}

ok G.parse('ab cd'), 'the site runs and plans its callee';

# A mixin overrides the called rule: the same call site, another callee.
role Digits { token word { \d+ } }
my $digits = G but Digits;
ok $digits.parse('12 34'), 'a mixin answers the planned call with its own rule';
nok $digits.parse('ab cd'), 'the mixin does not keep the base callee';
ok G.parse('ab cd'), 'the base grammar still calls its own rule';

# A rule declared in a routine reads the routine's variable: each run of
# the routine captures a fresh scope, which the call must see.
sub make(Str $want) {
    my $w = $want;
    grammar H {
        token TOP { <piece> }
        token piece { $w }
    }
    H
}
ok make('x').parse('x'), 'the captured variable of the first run';
ok make('y').parse('y'), 'the captured variable of a later run';
