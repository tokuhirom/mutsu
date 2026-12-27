use Test;

# A type capture in a declaration declares a type in the scope around it
# (#25006).

{
    my (::T $x) := (5,);
    is T.^name, 'Int', 'a bound signature captures the type';
    is $x, 5, 'and its variable has the value';
    my T $y = 6;
    is $y, 6, 'the type constrains a variable';
    dies-ok { my T $z = "a" }, 'which refuses another type';
    sub takes(T $p) { $p }
    is takes(7), 7, 'and a parameter';
    is T(7.5), 7, 'it can be called as a coercion';
    is (sub { T })().^name, 'Int', 'a routine inside sees it';
}
{
    my (::T $x) := ("a",);
    is T.^name, 'Str', 'another block has its own';
}
{
    my (::T $x, T $y) := (5, 6);
    is $y, 6, 'a later element may be of the type';
    dies-ok { my (::U $a, U $b) := (5, "b") }, 'and is checked against it';
}
{
    my ($a, (::T $x)) := (1, (2.5,));
    is T.^name, 'Rat', 'in a nested signature';
    my (::U :$n) := \(n => "s");
    is U.^name, 'Str', 'on a named element';
    my (::V \v) := (1e0,);
    is V.^name, 'Num', 'on a sigilless element';
}
{
    my (::T $x = 7) := ();
    is $x, 7, 'a default gives the variable its value';
    is T.^name, 'Int', 'and the type';
    sub defaulted(::T $x = 7, ::U :$n = "s") { "$x {T.^name} $n {U.^name}" }
    is defaulted(), '7 Int s Str', 'as for a parameter of a routine';
    is defaulted("a"), 'a Str s Str', 'whose argument wins';
    sub optional(::T $x?) { T.^name }
    is optional(), 'Any', 'an omitted argument leaves the type of the default';
}
{
    my (::T $x) = (5,);
    is T.^name, 'NQPMu', 'a list assignment binds no type';
    my ::U $y;
    is U.^name, 'NQPMu', 'nor does a plain declaration';
}

done-testing;
