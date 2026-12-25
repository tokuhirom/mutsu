use Test;

# `for ($a) { ... }` loops over the variable `$a`, as `for $a { ... }` does.

plan 7;

my $a = 1;
for ($a) { $_ = 5 }
is $a, 5, 'an assignment to $_';
for ($a) { $_++ }
is $a, 6, 'an increment';
.++ for ($a);
is $a, 7, 'a statement modifier';

my $s = 'ab';
s/b/c/ for ($s);
is $s, 'ac', 's///';

my $list = [1, 2];
my $times = 0;
for ($list) { $times++; .push(3) }
is $times, 1, 'an array in the variable is one item';
is-deeply $list, [1, 2, 3], '... which a method changes in place';

for ($a) -> $v is rw { $v = 9 }
is $a, 9, 'a parameter that is rw';
