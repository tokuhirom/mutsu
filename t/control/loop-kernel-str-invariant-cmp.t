use Test;

# A `Str` comparison whose operands no statement in the loop writes is
# computed once per loop-kernel run and then reused. A comparison over a
# variable the loop assigns must still see each new value.

plan 6;

my $a = "delta";
my $b = "delt" ~ "a";
my $c = "echo" ~ "";

my $n = 0;
for 1..1000 { $n++ if $a eq $b; $n-- if $a lt $b; $n += 2 if $a ne $c; $n += 3 if $c gt $a }
is $n, 6000, 'invariant eq / lt / ne / gt over two variables';

$n = 0;
for 1..1000 { $n++ if $a le "delta"; $n++ if "zz" ge $a; $n++ if $a eq "nope" }
is $n, 2000, 'invariant comparisons against constants';

$n = 0;
for 1..1000 -> $i { $n++ if $a eq $c; $c = $i %% 2 ?? "delta" !! "x" ~ $i if $i > 500 }
is $n, 249, 'a variable assigned later in the loop is compared afresh';

$n = 0;
for 1..1000 -> $i { $n++ if $a eq $b; $b = "d" ~ "elta" if $i == 300; $b = "q" if $i == 600 }
is $n, 600, 'a rarely assigned variable is compared afresh';

my $s = "a";
$n = 0;
for 1..1000 -> $i { $n++ if $s eq "a"; $s = $i > 400 ?? "b" !! "a" }
is $n, 401, 'a variable assigned every iteration is compared afresh';

$a = "zulu";
$n = 0;
for 1..1000 { $n++ if $a gt $b }
is $n, 1000, 'a later loop sees the new value';
