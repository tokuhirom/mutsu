use Test;

# `$seq[1].value = 8` writes what the Pair holds; the element of the Seq is not
# assigned to, so there is nothing to refuse (#24307).

plan 9;

my @a = 1..3;
my $p = @a.map({ 1 => $_ }).cache;
$p[1].value = 8;
is-deeply @a, [1, 8, 3], 'a cached .map';
$p = @a.map({ 1 => $_ }).List;
$p[2].value++;
is-deeply @a, [1, 8, 4], 'its List, and a step';
$p = gather { for @a -> $x is rw { take 1 => $x } }
$p.cache;
$p[0].value += 6;
is-deeply @a, [7, 8, 4], 'a gather, and an operator';

my class A { has $.x is rw; has $.y = 1 }
my $objects = (1..2).map({ A.new(x => $_) });
$objects[1].x = 5;
is $objects[1].x, 5, 'an accessor of an object';
throws-like { $objects[1].y = 5 }, X::Assignment::RO, 'one that is not rw refuses';

my $s = (1..3).map({ $_ });
throws-like { $s[1] = 8 }, Exception, message => /immutable/, 'an element that is a value still refuses =';
throws-like { $s[1] += 8 }, Exception, message => /'2'|'(2)'/, '... and an operator, named by its value';
throws-like { $s[1]++ }, Exception, message => /'postfix:<++>'/, '... and a step';
is-deeply $s.List, (1, 2, 3), 'and is as it was';
