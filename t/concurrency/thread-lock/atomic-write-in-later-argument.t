use Test;

# An argument is passed as its container, so it shows what an atomic operation in
# a later argument writes to it (#24312). Expected values from rakudo.

plan 22;

my atomicint $i = 0;
my $x = 1;
my @a = 1, 2;
sub f(**@v) { @v.join(" ") }

is f($i, atomic-fetch-add($i, 3)), '3 0', 'f($i, atomic-fetch-add($i, 3))';
is f($i, atomic-add-fetch($i, 3)), '6 6', 'f($i, atomic-add-fetch($i, 3))';
is f($i, atomic-fetch-sub($i, 1)), '5 6', 'f($i, atomic-fetch-sub($i, 1))';
is f($i, atomic-sub-fetch($i, 1)), '4 4', 'f($i, atomic-sub-fetch($i, 1))';
is f($i, $i⚛++), '5 4', 'f($i, $i⚛++)';
is f($i, ++⚛$i), '6 6', 'f($i, ++⚛$i)';
is f($i, $i⚛--), '5 6', 'f($i, $i⚛--)';
is f($i, --⚛$i), '4 4', 'f($i, --⚛$i)';
is f($i, ($i ⚛+= 3)), '7 7', 'f($i, ($i ⚛+= 3))';
is f($i, ($i ⚛-= 1)), '6 6', 'f($i, ($i ⚛-= 1))';
is f($i, ($i ⚛= 9)), '9 9', 'f($i, ($i ⚛= 9))';
is f($i, atomic-assign($i, 3)), '3 3', 'f($i, atomic-assign($i, 3))';
is f($i, atomic-inc-fetch($i), atomic-fetch-inc($i), atomic-fetch($i)), '5 4 4 5', 'f($i, atomic-inc-fetch($i), atomic-fetch-inc($i), atomic-fetch($i))';
is f($i, atomic-dec-fetch($i), atomic-fetch-dec($i)), '3 4 4', 'f($i, atomic-dec-fetch($i), atomic-fetch-dec($i))';
is f(⚛$i, $i⚛++), '3 3', 'f(⚛$i, $i⚛++)';
is $i + $i⚛++, '9', '$i + $i⚛++';
is f($x, cas($x, 1, 2)), '2 1', 'f($x, cas($x, 1, 2))';
is f($x, cas($x, { $_ + 1 })), '3 3', 'f($x, cas($x, { $_ + 1 }))';
is f(@a[0], cas(@a[0], 1, 5)), '5 1', 'f(@a[0], cas(@a[0], 1, 5))';
is f(@a, cas(@a[1], 2, 6)), '5 6 2', 'f(@a, cas(@a[1], 2, 6))';

$i ⚛= 5;
sub inc { atomic-fetch-inc($i) }
is f($i, inc()), '6 5', 'a routine that writes the variable';
class C { has atomicint $!n; method m { f($!n, $!n⚛++) } }
is C.new.m, '1 0', 'an attribute';
