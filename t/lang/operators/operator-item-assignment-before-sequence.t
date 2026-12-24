use Test;

# `...` and `minmax` are list infixes, looser than item assignment, so the
# assignment is their left operand (#23654).
plan 25;

my $s = 1 ... 5;
is-deeply $s, 1, 'a declaration takes the first value';
$s = 2 ... 5;
is-deeply $s, 2, 'an assignment too';
$s = 3 ...^ 5;
is-deeply $s, 3, 'with ...^';
$s = 4 ^... 6;
is-deeply $s, 4, 'with ^...';
$s = 5 … 7;
is-deeply $s, 5, 'with the ellipsis character';
$s = 6 ... 7 ... 9;
is-deeply $s, 6, 'in a chain';
$s = 1 ... 3 and 4;
is-deeply $s, 1, 'before a loose and';
$s = 7 ... 9 if True;
is-deeply $s, 7, 'with a statement modifier';
$s += 1 ... 5;
is-deeply $s, 8, 'a compound assignment';
my $u;
$u //= 1 ... 5;
is-deeply $u, 1, 'and //=';
my Int $i = 1 ... 5;
is-deeply $i, 1, 'a typed variable';
our $o = 1 ... 5;
is-deeply $o, 1, 'an our variable';
state $st = 1 ... 5;
is-deeply $st, 1, 'a state variable';
$_ = 1 ... 5;
is-deeply $_, 1, 'the topic';

my $calls = 0;
my $n = 1, { $calls++; $_ + 1 } ... 4;
is-deeply $n, 1, 'a comma ends the assignment';
is $calls, 3, 'and the sequence after it runs';
throws-like { my $x = "a", { die "stop" } ... * }, X::AdHoc, message => 'stop',
    'an endless one too';

class A {
    has $.x;
    has @.y = 1 ... 5;
    method m { $!x = 2 ... 5; $!x }
}
class B { has $.x = 1 ... 5 }
is-deeply B.new.x, 1, 'an attribute default';
is-deeply A.new.y, [1, 2, 3, 4, 5], 'an array attribute takes the sequence';
is-deeply A.new.m, 2, 'an attribute assignment';

my $p = (1 ... 3);
is-deeply $p.List, (1, 2, 3), 'parentheses keep the sequence';
my @a = 1 ... 3;
is-deeply @a, [1, 2, 3], 'an array takes the sequence';
my $b := 1 ... 3;
is-deeply $b.List, (1, 2, 3), 'and a bind';
my $l = (1 ... 5).skip(1);
is-deeply $l.List, (2, 3, 4, 5), 'a method of a sequence in parentheses';

my $m;
{
    no worries;
    $m = 1 minmax 5;
}
is-deeply $m, 1, 'minmax';
