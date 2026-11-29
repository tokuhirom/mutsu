use Test;

# `~` writes an Int suffix from a stack buffer and gives a copied shared left
# operand headroom for the joins after it; the results and the operands'
# value semantics must not change.

plan 10;

my $name = "Rex";
my $legs = 4;
is $name ~ " has " ~ $legs ~ " legs", "Rex has 4 legs", 'a join chain with an Int';
is $name, "Rex", 'the shared left operand is untouched';
is "n" ~ -42, "n-42", 'a negative Int suffix';
is "n" ~ 0, "n0", 'zero';
is "n" ~ 9223372036854775807, "n9223372036854775807", 'the largest Int';
is "n" ~ -9223372036854775808, "n-9223372036854775808", 'the smallest Int';
is "n" ~ 2**70, "n1180591620717411303424", 'a big Int';
is "e\x[301]" ~ 5, "e\x[301]5", 'after a combining mark';

my @parts;
for ^3 -> $i {
    my $s = $name ~ "-" ~ $i;
    @parts.push($s);
}
is @parts.join(","), "Rex-0,Rex-1,Rex-2", 'each join in a loop is its own string';

my $long = "x" x 40;
my $joined = $long ~ 7;
is ($long.chars, $joined.chars), (40, 41), 'a copied left longer than the minimum buffer';
