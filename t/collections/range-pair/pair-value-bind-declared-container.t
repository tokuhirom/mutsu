use Test;

plan 8;

# `key => my $x` holds the declared variable's container, as `key => $x` does,
# so a bind to the pair's `.value` aliases the variable (#21649).

{
    my $q = 'x' => my $x;
    my $v := $q.value;
    $v = 3;
    is $x, 3, 'binding to .value of `k => my $x` aliases $x';
    my %h;
    %h<x> := $q.value;
    %h<x> = 4;
    is $x, 4, 'a hash element bound to .value writes $x';
    is $q.value.VAR.^name, 'Scalar', '.value.VAR is the Scalar';
}

{
    my $p = a => my Int $i;
    $p.value = 5;
    is $i, 5, 'assigning .value writes a typed declared variable';
}

# Getopt::Long's shape: bind each option pair's value into a hash, then
# assign through the hash.
sub collect(*@pairs) {
    my %hash;
    %hash{.key} := .value for @pairs;
    %hash<foo> = 9;
}
collect('foo' => my $foo);
is $foo, 9, 'binding pair values inside a sub reaches the caller variable';

{
    my @seen;
    for 1..2 {
        my $q = z => my $n;
        $q.value = $_;
        @seen.push: $n;
    }
    is-deeply @seen, [1, 2], 'each iteration declares a fresh variable';
}

is (a => my $r).raku, ':a(Any)', 'the pair still renders its value';
my $p2 = b => my $j = 7;
is $j, 7, '`k => my $j = 7` still initializes $j';
