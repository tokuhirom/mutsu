use Test;

# A plain `*%o` is filled on the light call path once a call site is warm
# (#22600), so every call here runs a few times.

plan 21;

sub all-same(&call) {
    my @r = (^4).map({ call() });
    @r.unique(:with(&[eqv])).elems == 1 ?? @r[0] !! @r.raku;
}
sub show(%h) { %h.sort(*.key).map({ .key ~ '=' ~ .value }).join(',') }

sub only(*%o)                       { show %o }
sub mixed($a, *%o)                  { "$a|" ~ show %o }
sub named($a, :$b, *%o)             { "$a|{$b // '-'}|" ~ show %o }
sub rename(:color(:$colour), *%o)   { "{$colour // '-'}|" ~ show %o }

is all-same({ only(x => 1, y => 2) }), 'x=1,y=2', 'all named arguments land in *%o';
is all-same({ only() }), '', 'no argument leaves it empty';
is all-same({ mixed(1, x => 2) }), '1|x=2', 'after a positional';
is all-same({ mixed(x => 2, 1) }), '1|x=2', 'a named argument before the positional';
is all-same({ named(1, b => 2, c => 3) }), '1|2|c=3', 'a declared named parameter takes its own';
is all-same({ named(1, c => 3) }), '1|-|c=3', 'an omitted one stays out';
is all-same({ named(1, c => 3, c => 4) }), '1|-|c=4', 'the last of two equal names wins';
is all-same({ rename(color => 1, z => 2) }), '1|z=2', 'a renamed parameter takes its outer name';
is all-same({ rename(colour => 1, z => 2) }), '1|z=2', 'and its inner name';

# Arguments that are variables keep their container.
sub assign(*%o) { %o<x> = 7 }
{
    my $x;
    is all-same({ $x = 1; assign(:$x); $x }), 7, 'an element of *%o is the variable :$x';
    is all-same({ $x = 1; assign(x => $x); $x }), 7, 'and that of x => $x';
}
sub set-rw(:$x! is rw) { $x = 9 }
sub relay(*%o) { set-rw(|%o) }
{
    my $x;
    is all-same({ $x = 1; relay(:$x); $x }), 9, '|%o hands the container on';
}
{
    my $x = 1;
    my %seen;
    for 1..4 { mixed(1, y => 2); assign(:$x) }
    is $x, 7, 'a value call does not warm the lane for a variable one';
}

# Values without a container cannot be assigned.
is all-same({ (try { assign(x => 1); 'assigned' }) // 'died' }), 'died',
    'a literal argument is immutable in *%o';

sub fresh(*%o) { %o<n> = 1; %o.elems }
is all-same({ fresh(m => 2) }), 2, 'every call fills a new hash';

sub outer-typed() {
    my Int %o = a => 1;
    my sub inner(*%o) { %o<s> = 'str'; %o<s> }
    all-same({ inner(q => 1) });
}
is outer-typed(), 'str', 'the type of an outer %o does not apply';

sub kinds(*%o) { (%o<t>.^name, %o<p>.^name).join(' ') }
is all-same({ kinds(t => Int, p => (a => 1)) }), 'Int Pair', 'type object and Pair values';

throws-like { for ^4 { only(1, x => 1) } }, Exception, 'a surplus positional still dies';

# The same warm path, with an array parameter and a named argument: another kind
# of argument must still bind.
sub count(@a, :$x) { "{@a.elems}-{$x // 'none'}" }
sub one-site(\v) { count(v, x => 5) }
is (one-site([1, 2]) for ^4).unique.join(' '), '2-5', 'an Array argument';
is one-site((1, 2, 3).Seq), '3-5', 'then a Seq at the same call site';
is one-site(1..4), '4-5', 'then a Range';
