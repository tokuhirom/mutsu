use Test;

# A regex value boolifies by matching the `$_` of the scope its literal was
# written in (rakudo 6.d). A frame whose only use of `$_` is a regex literal
# still owns (a routine) or shares (a block) that topic (#21463).

plan 14;

$_ = 'c';
my $r = { /a/ };
$_ = 'a';
ok ?$r(), 'a block called with no argument shares its creator\'s $_ at call time';
my $m = $r();
$_ = 'c';
nok ?$m, '... and its regex follows a later assignment to that $_';
$_ = 'a';
ok ?$m, '... back to a matching value';

$_ = 'x';
sub f { /x/ }
nok ?f(), 'a routine\'s regex matches the routine\'s own $_, not the caller\'s';
nok ?f(), '... on every call';
nok f().so, '.so of that regex (silently, the topic is undefined)';
nok f().Bool, '.Bool of that regex';
my $branch = do if f() { 'T' } else { 'F' };
is $branch, 'F', 'if on the regex a routine returned';

sub g { $_ = 'x'; /x/ }
ok ?g(), 'a routine that sets its own $_ matches against it';

nok so({ /b/ }()), 'a block called with no argument against a non-matching outer $_';
is ('c', 'ab').first(-> $x { /b/ }), Nil, 'first: a pointy block\'s regex matches the outer $_';
is ('c', 'ab').first({ /b/ }), 'ab', 'first: a bare block\'s regex matches the element';

my &h = { /foo/ };
ok so(h('foo')), 'a block\'s regex matches the argument bound to its $_';
nok so(h('bar')), '... and not another one';
