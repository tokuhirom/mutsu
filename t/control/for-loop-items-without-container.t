use v6;
use Test;

# An item of a List that is no container is the value itself (#24412): `.VAR`
# of a sigilless parameter answers it, and there is nothing to assign to.

plan 30;

my $refusal = X::Assignment::RO;

# --- one parameter
{
    sub pair { (1, 2) }
    my @kinds;
    for pair() -> \e { @kinds.push: e.VAR.^name }
    is @kinds.join(","), "Int,Int", ".VAR of the items a routine returned";
    throws-like { for pair() -> \e { e = 3 } }, $refusal, "... which refuse an assignment";
    throws-like { for pair() -> \e { e++ } }, X::Multi::NoMatch, "... and an increment";
}
{
    my \x = (1, 2);
    my @kinds;
    for x -> \e { @kinds.push: e.VAR.^name }
    is @kinds.join(","), "Int,Int", ".VAR of the items of a sigilless list";
    throws-like { for x -> \e { e = 3 } }, $refusal, "... which refuse an assignment";
    my @raw;
    for x -> $e is raw { @raw.push: $e.VAR.^name }
    is @raw.join(","), "Int,Int", "... also through an `is raw` parameter";
}
{
    sub kinds(\l) { my @k; for l -> \e { @k.push: e.VAR.^name }; @k.join(",") }
    my @a = 1, 2;
    is kinds((1, 2)), "Int,Int", "a List argument has bare items";
    is kinds(@a), "Scalar,Scalar", "an Array argument has containers";
    is kinds((@a[0], 2)), "Scalar,Int", "a List keeps the container of an element";
    is kinds(1..2), "Int,Int", "a Range has bare items";
    is kinds((1, 2).Seq), "Int,Int", "so has a Seq";
    my $s = (1, 2);
    is kinds($s), "Scalar", "a list in a `\$` is one item, in its container";
}
{
    my $s = 1;
    my \x = ($s, 2);
    try { for x -> \e { e = 7 } }
    is $s, 7, "a variable in a list is assigned";
    isa-ok $!, $refusal, "... and the bare item after it refuses";
}

# --- several parameters
{
    my @kinds;
    for (1, 2, 3, 4) -> \a, \b { @kinds.push: a.VAR.^name, b.VAR.^name }
    is @kinds.join(","), "Int,Int,Int,Int", ".VAR of two parameters";
    throws-like { for (1, 2) -> \a, \b { b = 3 } }, $refusal, "... which refuse an assignment";
}
{
    my @a = 1, 2;
    my @kinds;
    for @a.kv -> \k, \v { @kinds.push: k.VAR.^name, v.VAR.^name }
    is @kinds.join(","), "Int,Scalar,Int,Scalar", "a key is a value and an element a container";
    throws-like { for @a.kv -> \k, \v { k = 3 } }, $refusal, "a key refuses an assignment";
    for @a.kv -> \k, \v { v = 7 }
    is @a, [7, 7], "... and the element takes it";
}
{
    my %h = a => 1;
    my @kinds;
    for %h.kv -> \k, \v { @kinds.push: k.VAR.^name, v.VAR.^name; v = 5 }
    is @kinds.join(","), "Str,Scalar", "the same for a hash";
    is %h<a>, 5, "... whose value is assigned";
    throws-like { for %h.kv -> \k, \v { k = "b" } }, $refusal, "... and whose key is not";
}
{
    my $b = BagHash.new(<a a>);
    for $b.kv -> \k, \v { v = 5 }
    is $b<a>, 5, "the weight of a BagHash is assigned";
    my $s = Set.new(<a>);
    throws-like { for $s.kv -> \k, \v { v = 5 } }, $refusal, "... the one of a Set is not";
}
{
    my $s = 1;
    my @seen;
    for (1, 2, $s, 4) -> \a, \b { try a = 8; @seen.push: a }
    is @seen.join(","), "1,8", "each round settles its own items";
    is $s, 8, "... and assigns the variable";
}
{
    my @a = 1, 2, 3, 4;
    for @a -> \a, \b { a = 9; b++ }
    is @a, [9, 3, 9, 5], "two parameters over an Array are its elements";
}

# --- sigilless names
{
    sub kind(\x) { x.VAR.^name }
    my $s = 3;
    is kind(3), "Int", "a value argument has no container";
    is kind($s), "Scalar", "a variable has";
    my \x = (5, 6)[0];
    is kind(x), "Int", "a sigilless name of a list item hands on the value";
}
