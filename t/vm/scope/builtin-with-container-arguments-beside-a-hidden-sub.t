use Test;

# A sub named like a built-in routine in another scope leaves the calls of the
# built-in one as they are, also those that make their container (#25877).

plan 18;

{ my sub push(|)    { 'own' } }
{ my sub unshift(|) { 'own' } }
{ my sub append(|)  { 'own' } }
{ my sub prepend(|) { 'own' } }
{ my sub pop(|)     { 'own' } }
{ my sub shift(|)   { 'own' } }
{ my sub splice(|)  { 'own' } }
{ my sub comb(|)    { 'own' } }
{ my sub split(|)   { 'own' } }
{ my sub rand(|)    { 'own' } }
{ my sub now(|)     { 'own' } }
{ my sub cas(|)     { 'own' } }

my %h;
push(%h<a>, 1);
unshift(%h<b>, 1);
append(%h<c>, 1, 2);
prepend(%h<d>, 1, 2);
is-deeply %h<a>, $[1], 'push of a missing element';
is-deeply %h<b>, $[1], 'unshift';
is-deeply %h<c>, $[1, 2], 'append';
is-deeply %h<d>, $[1, 2], 'prepend';

my @b;
push(@b[2], 5);
is-deeply @b[2], $[5], 'push of a missing element of an array';
my $s;
push $s, 4;
is-deeply $s, $[4], 'push of an undefined variable';

my @a = 1..5;
is pop(@a), 5, 'pop';
is shift(@a), 1, 'shift';
splice(@a, 1, 1);
is-deeply @a, [2, 4], 'splice';
throws-like 'my @a; { my sub push(|) { } }; push @a, 1, :x', X::Multi::NoMatch,
    'push takes no named argument';

is-deeply comb(/\w/, 'ab').List, ('a', 'b'), 'comb with a regex';
is-deeply comb(/\w/, 'abc', 2).List, ('a', 'b'), '... and a limit';
is-deeply split(/\W/, 'a,b').List, ('a', 'b'), 'split with a regex';
ok rand < 1, 'rand';
isa-ok now, Instant, 'now';
my $n = 1;
cas($n, 1, 5);
is $n, 5, 'cas';

sub combs { comb(/\w/, 'ab').List }
sub random { rand < 1 }
{
    my sub comb(|) { 'own' }
    my sub rand(|) { 'own' }
    is-deeply combs(), ('a', 'b'), 'comb called from a scope with a sub comb';
    ok random(), 'rand called from a scope with a sub rand';
}
