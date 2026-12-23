use Test;

# `=` and `=>` are both item assignments, and right-associative: the pair is
# what is assigned, whatever its key looks like (#23383).

my class C {
    has $.s is rw;
    has @.a is rw;
    has %.h is rw;
    method inner { self.s = 1 => 2; self }
}
my $c = C.new;
$c.s = 1 => 2;
is-deeply $c.s, (1 => 2), 'an accessor and a number key';
$c.s = "x" => 2;
is-deeply $c.s, (x => 2), 'a string key';
my $key = "k";
$c.s = $key => 2;
is $c.s.key, 'k', 'a variable key';
$c.s = x => 2;
is-deeply $c.s, (x => 2), 'a bare word key';
$c.s = 1 => 2 => 3;
is-deeply $c.s, (1 => (2 => 3)), 'a pair of a pair';
$c.s = $c.s.key + 1 => 7;
is-deeply $c.s, (2 => 7), 'an expression as the key';
$c.h = "x" => 2;
is-deeply $c.h, {x => 2}, 'a % attribute';
$c.h = "x" => 2, "y" => 3;
is-deeply $c.h, {x => 2, y => 3}, 'and a list of pairs';
$c.h = "x" => 2, y => 3, 4 => 5;
is-deeply $c.h.elems, 3, 'of mixed keys';
$c.a = 1 => 2, 3;
is-deeply $c.a, [1 => 2, 3], 'an @ attribute';
$c.a[1] = "p" => 9;
is-deeply $c.a[1], (p => 9), 'an element of it';
$c.h<z> = "p" => 9;
is-deeply $c.h<z>, (p => 9), 'a hash entry';
is-deeply C.new.inner.s, (1 => 2), 'on self';

my $r = ($c.s = 5 => 6);
is-deeply $r, (5 => 6), 'the assignment is the pair';
is-deeply $c.s, (5 => 6), 'in parentheses';

my $v;
my @list = ($v = 1 => 2), 3;
is-deeply $v, (1 => 2), 'a variable in a list';
if $v = "a" => 1 { }
is-deeply $v, (a => 1), 'in a condition';
$v = Nil;
$v //= "a" => 1;
is-deeply $v, (a => 1), 'a compound assignment';
$c.s = Nil;
$c.s //= "a" => 1;
is-deeply $c.s, (a => 1), 'to an accessor';

done-testing;
