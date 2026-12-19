use Test;

# A `<name>` call site keeps its resolved callee between calls (ADR-22757
# R1). Each case changes what the call resolves to after the site has run,
# and the next call must see the change.

plan 12;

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

# A proto call where no candidate can begin fails before its frame is set
# up; a mixin adding a candidate that begins there must be seen.
grammar P {
    token TOP { <item>+ }
    proto token item {*}
    token item:sym<a> { 'a' }
    token item:sym<b> { 'b' }
}
ok P.parse('abba'), 'the proto ranks its candidates';
nok P.parse('abc'), 'no candidate begins with c';
role WithC { token item:sym<c> { 'c' } }
ok (P but WithC).parse('abc'), 'a mixin candidate that begins with c is called';

# Backtracking reaches the same proto and the same `|` at the same position
# again: the ranking an rx run remembers there must stay the one a fresh
# measurement gives, so each alternative still wins where it should.
grammar Q {
    token TOP { <num> 'x' | <num> 'y' | <word> }
    proto token num {*}
    token num:sym<long> { 'ab' 'c'? }
    token num:sym<short> { 'a' }
    token word { 'ab' | 'abz' | 'a' }
}
is ~Q.parse('abcy')<num>, 'abc', 'the proto ranking holds on the second try';
ok Q.parse('ay'), 'a shorter candidate still wins when the longer cannot';
is ~Q.parse('abz')<word>, 'abz', 'a `|` reached again ranks its branches the same way';
