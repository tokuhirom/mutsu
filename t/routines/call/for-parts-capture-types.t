use Test;

# `::T` on a part of a sub-signature a loop unpacks, and `$_` in a `given`
# whose parameter took the topic (#23638).

plan 7;

my @names;
for ((1,), ("a",)) -> (::T $a) { @names.push(T.^name) }
is @names, <Int Str>, 'the only part';

@names = ();
for (1, "x"), ("a", 2) -> (::T $a, ::U $b) { @names.push(T.^name ~ U.^name) }
is @names, <IntStr StrInt>, 'two parts';

@names = ();
for (1, 2), ("a", "b") -> $x (::T $a, T $b) { my T $c = $b; @names.push($c.^name) }
is @names, <Int Str>, 'the type of a later part and of a variable';

@names = ();
for 1, ("a", 2), "b", (3e0, 4) -> ::T $x, (::U $a, $b) { @names.push(T.^name ~ U.^name) }
is @names, <IntStr StrNum>, 'beside another parameter';

throws-like { for (("a", 3),) -> (::T $a, T $b) { } }, X::TypeCheck::Binding::Parameter,
    message => "Type check failed in binding to parameter '\$b'; expected Str but got Int (3)",
    'the message names the captured type';

{
    my $seen;
    given 5 -> $x { $seen = $_ }
    ok $seen === Any, 'a topic nobody set is Any in a `given` with a parameter';
    given 5 -> |c { $seen = $_ }
    ok $seen === Any, '... and in one with a capture';
}
