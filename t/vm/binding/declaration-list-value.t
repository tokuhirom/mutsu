use Test;

# A list that starts with a declaration has all of its items as its value, also
# as the last statement of a block (#23434).

plan 33;

sub two       { my $x = 1, my $y }
sub three     { my $x = 1, my $y = 2, my $z = 3 }
sub plain     { my $x, 5 }
sub arrayed   { my @a, 5 }
sub hash      { my %h, 5 }
sub group     { my ($x, $y), 5 }
sub one-group { my ($x), 5 }
sub group-my  { my ($x, $y), my $z = 3 }
sub trailing  { my $x, }
sub defaulted { my $x is default(3), 5 }
sub later     { my $x, $x = 3 }
sub mixed     { my @x, my %y }
is-deeply two, (1, Any), 'two declarations';
is-deeply three, (1, 2, 3), 'three declarations';
is-deeply plain, (Any, 5), 'a scalar and a value';
is arrayed.raku, '([], 5)', 'an array and a value';
is hash.raku, '({}, 5)', 'a hash and a value';
is-deeply group, ((Any, Any), 5), 'a group and a value';
is-deeply one-group, ((Any,), 5), 'a group of one and a value';
is-deeply group-my, ((Any, Any), 3), 'a group and a declaration';
is-deeply trailing, (Any,), 'a trailing comma';
is-deeply defaulted, (3, 5), 'a scalar with a default';
is-deeply later, (3, 3), 'an assignment further on is seen';
is mixed.raku, '([], {})', 'an array and a hash';

# A group alone.
sub alone       { my ($x, $y) }
sub alone-one   { my ($x) }
sub alone-mixed { my ($x, @y, %z) }
sub alone-typed { my Int ($x, $y) }
sub alone-state { state ($x, $y) }
sub in-if       { if 1 { my ($x, $y) } }
sub in-given    { given 1 { my ($x, $y) } }
is-deeply alone, (Any, Any), 'a group';
is-deeply alone-one, (Any,), 'a group of one';
is alone-mixed.raku, '(Any, [], {})', 'a group of several kinds';
is-deeply alone-typed, (Int, Int), 'a typed group';
is-deeply alone-state, (Any, Any), 'a state group';
is-deeply in-if, (Any, Any), 'in an if';
is-deeply in-given, (Any, Any), 'in a given';
is-deeply (do { my ($x, $y) }), (Any, Any), 'in a do block';
is-deeply { my ($x, $y) }(), (Any, Any), 'in a block';
is-deeply EVAL('my ($x, $y)'), (Any, Any), 'in an EVAL';
is-deeply EVAL('my ($x, $y), 5'), ((Any, Any), 5), 'a group and a value in an EVAL';
is-deeply (1..2).map({ my ($x, $y) }).List, ((Any, Any), (Any, Any)), 'in a map block';
is-deeply (1, 2).map({ my $x = $_, 5 }).List, ((1, 5), (2, 5)), 'an initialized scalar in a map block';

my $seen = 0;
sub effects { my @a, $seen++, $seen++ }
effects;
is $seen, 2, 'every item is evaluated once';

# A `try` block, and a body with a CATCH, answer their last declaration too.
is-deeply (try { my $x = 1 }), 1, 'try, one variable';
is-deeply (try { my $x = 1, my $y = 2 }), (1, 2), 'try, two declarations';
is (try { my \x = 7 }), 7, 'try, a sigilless term';
is (try { my class InTry {} }).^name, 'InTry', 'try, a class';
is (try { my sub in-try { 1 } }).name, 'in-try', 'try, a sub';
{
    sub f { CATCH { default { } }; my $x = 3 }
    is f(), 3, 'a body with a CATCH';
    sub g { my $x = 3; CATCH { default { } } }
    nok g().defined, 'a CATCH after the declaration sinks it';
}
