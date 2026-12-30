use v6;
use Test;

# A loop's own variables end with it and keep their own type, however long the
# loop ran (loops of 16 iterations and more run in native code).

plan 14;

sub refused(&store) { try { store(); return False }; True }

my Str $range = 'a';
for 1..600 { my Int $range = 1 }
ok refused({ $range = 42.self }), 'a range: the outer type holds after a typed `my` of the body';
is $range, 'a', 'and the outer value';

my Str $while = 'a';
my $i = 0;
while $i++ < 600 { my Int $while = 1 }
ok refused({ $while = 42.self }), 'a while loop';

my Str $cstyle = 'a';
loop (my $j = 0; $j < 600; $j++) { my Int $cstyle = 1 }
ok refused({ $cstyle = 42.self }), 'a C-style loop';

my Str $list = 'a';
my @items = 1..40;
for @items { my Int $list = $_ }
ok refused({ $list = 42.self }), 'a list';
is $list, 'a', 'and its value';

my Int $untyped = 7;
for 1..600 { my $untyped = 1e0 }
is $untyped, 7, 'an untyped `my` in the body';
ok refused({ $untyped = 'x'.self }), 'and the outer type';

my $plain = 7;
for 1..600 { my Int $plain = 1 }
$plain = 'x';
is $plain, 'x', 'an untyped outer variable takes no type from the body';

my Str $last = 'a';
for 1..600 { my Int $last = $_; last if $last == 300 }
is $last, 'a', 'a loop that ends early';

my Str $nested = 'a';
for 1..20 { for 1..20 { my Int $nested = 1 }; my Num $nested = 1e0 }
is $nested, 'a', 'nested loops';

sub routine { my Str $s = 'a'; for 1..600 { my Int $s = 1 }; $s }
is (routine() xx 3).join, 'aaa', 'in a routine';

for @items { my $inner = $_ }
nok (try EVAL '$inner; True'), 'an EVAL after a list loop does not see the body\'s variable';
my $shadow = 99;
for @items { my $shadow = $_ }
is EVAL('$shadow'), 99, 'but the outer one of that name';
