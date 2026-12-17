use Test;

# Loops whose body assigns `Str` values built with `~` (ADR-22513): a loop
# kernel holds them in its `Str` lanes and stores the final value once.
# Each answer must be what the generic path gives.

plan 12;

{
    my $a = "ab";
    my $t = "";
    my int $i = 0;
    while $i < 3000 { $t = $a ~ "x"; $i = $i + 1; }
    is $t, "abx", 'a slot and a constant';
}

{
    my $t = "";
    my int $i = 0;
    while $i < 3000 { $t = $t ~ "x"; $i = $i + 1; }
    is $t.chars, 3000, 'a slot grows from its own value';
}

{
    my $t = "";
    for ^3000 -> $i { $t = "k" ~ $i; }
    is $t, "k2999", 'a constant and an Int';
}

{
    my $a = "<";
    my $t = "";
    my int $i = 0;
    while $i < 3000 { $t = $a ~ $i ~ ">"; $i = $i + 1; }
    is $t, "<2999>", 'a chain of three pieces';
}

{
    my $a = "p";
    my $b = "";
    my $t = "";
    my int $i = 0;
    while $i < 3000 { $b = $a ~ "q"; $t = $b ~ $b; $i = $i + 1; }
    is $t, "pqpq", 'one assigned slot read by the next statement';
}

{
    # The multiplication overflows past 2**63 at iteration 40 and is
    # rerun generically: the iteration's append must happen once.
    my $t = "";
    my $n = 1;
    my int $i = 0;
    while $i < 3000 { $t = $t ~ "x"; $n = $n * 3; $i = $i + 1; }
    is $t.chars, 3000, 'a bailed iteration appends once';
    is $n, 3 ** 3000, 'the rerun computes the big Int';
}

{
    my $t = "e";
    my int $i = 0;
    while $i < 500 { $t = $t ~ "\x[301]"; $i = $i + 1; }
    is $t.chars, 1, 'combining marks compose as with the generic `~`';
}

{
    my $x = "";
    my $t := $x;
    my int $i = 0;
    while $i < 3000 { $t = $t ~ "a"; $i = $i + 1; }
    is $x.chars, 3000, 'a store through a bound alias reaches its target';
}

{
    my $t = "s";
    my int $i = 0;
    while $i < 3000 { $t = $t ~ ""; $i = $i + 1; }
    isa-ok $t, Str, 'the stored value is a Str';
    is $t, "s", 'an empty suffix leaves the value';
}

{
    sub infix:<~>($a, $b) { sprintf("[%s|%s]", $a, $b) }
    my $t = "";
    my int $i = 0;
    while $i < 20 { $t = "a" ~ "b"; $i = $i + 1; }
    is $t, "[a|b]", 'a user infix:<~> is called';
}
