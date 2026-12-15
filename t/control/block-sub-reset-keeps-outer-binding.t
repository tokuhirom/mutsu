use Test;

# A bare block that declares a `sub` resets its own `my $x` slots at block
# entry. That reset must not write through a container another binding left
# in the slot: an outer `my $a := 1`, or a sibling scope's `my $c := "lit"`
# (RakuPM's t/builder-quote.t).

plan 4;

my $a := 1;
{
    sub o { 1 }
    my $a = 5;
    is $a, 5, 'inner my over an outer readonly binding';
}
is $a, 1, 'outer binding untouched';

for ('a',) -> $path { my $code := "x$path"; }
{
    sub q($p) { $p }
    my $path = "C";
    my $code = q($path);
    is $code, "C", 'sibling block reuses a slot a := binding held';
}

{
    my $r = f().defined;
    my $x = 2;
    sub f { $x }
    nok $r, 'a hoisted sub sees the block-own variable as undefined';
}
