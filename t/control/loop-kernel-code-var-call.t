use Test;

plan 8;

# A loop calling a routine through a frame's own `&h` slot calls the routine
# the slot holds (#9912), whatever path runs the loop.

sub g($x) { $x + 1 }
sub k($x) { $x * 2 }
my &h = &g;
my $s = 0;
for ^100 { $s += h($_) }
is $s, 5050, 'a sub through my &h';

&h = &k;
$s = 0;
for ^100 { $s += h($_) }
is $s, 9900, 'the routine the slot holds when the loop starts';

my @seen;
for ^4 {
    &h = $_ %% 2 ?? &g !! &k;
    @seen.push: h($_);
}
is @seen.join(','), '1,2,3,6', 'a loop that rebinds &h calls each binding';

my &w = -> $x { $x + 10 };
$s = 0;
for ^100 { $s += w($_) }
is $s, 5950, 'a pointy block through my &w';

sub big($x) { $x ** 70 }
my &b = &big;
my $t;
for ^3 { $t = b($_ + 2) }
is $t, 4 ** 70, 'a result past the native range';

multi mm(Int $x) { $x + 100 }
my &m = &mm;
$s = 0;
for ^10 { $s += m($_) }
is $s, 1045, 'a multi through its code variable';

sub f(Int $x --> Int) { $x - 1 }
my &ff = &f;
$s = 0;
for ^10 { $s += ff($_) }
is $s, 35, 'a sub with a return type';

&h = &g;
&g.wrap(-> $x { callsame() * 1000 });
$s = 0;
for ^3 { $s += h($_) }
is $s, 6000, 'a wrapped routine runs its wrapper';
