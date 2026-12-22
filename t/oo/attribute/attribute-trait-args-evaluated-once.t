use v6;
use Test;

# An attribute trait's argument is evaluated once, when the class is
# composed, after the statements before the class: not in an earlier
# forward-declaration pass, and not again for each instance (#23027).

plan 5;

my $runs;
class H { has $.a is default(do { $runs++; 1 }) }
H.new; H.new;
is $runs, 1, 'an is default argument runs once, not per .new';
is H.new.a, 1, 'the instance still starts with the default';

class G { has $.a is default([]) }
ok G.new.a === G.new.a, 'every instance starts with the same default object';

my $warnings = 0;
{
    CONTROL { when CX::Warn { $warnings++; .resume } }
    is EVAL('constant C = "e"; class H2 { has $.a is default("x {C}") }; H2.new.a'), 'x e',
        'in EVAL, a default reading an earlier constant sees its value';
}
is $warnings, 0, 'and no uninitialized-value warning comes from an earlier pass';
