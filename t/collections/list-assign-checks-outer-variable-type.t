use Test;

# An assignment inside an expression checks the type of a variable that the
# enclosing routine declares, as a statement does (#25795).

plan 25;

sub list-assign { my Int $k = 1; my $l; my sub f { ($k, $l) = "x", 6 }; f(); $k }
throws-like { list-assign() }, X::TypeCheck::Assignment, 'a list assignment in a nested sub';

sub with-parameter { my Int $k = 1; my $l; my sub f($z) { ($l, $k) = 6, $z }; f("x"); $k }
throws-like { with-parameter() }, X::TypeCheck::Assignment, 'in one with a parameter';

sub chained { my Int $k = 1; my $l; my sub f { my ($a, $b) = ($k, $l) = "x", 6 }; f(); $k }
throws-like { chained() }, X::TypeCheck::Assignment, 'as the source of another';

sub inner-list { my Int $k = 1; my $l; my $m; my sub f { (($k, $l), $m) = ("x", 6), 7 }; f(); $k }
throws-like { inner-list() }, X::TypeCheck::Assignment, 'a list inside the list';

sub two-deep { my Int $k = 1; my $l; my sub f { my sub g { ($k, $l) = "x", 6 }; g() }; f(); $k }
throws-like { two-deep() }, X::TypeCheck::Assignment, 'two subs deep';

sub argument { my Int $k = 1; my sub f { my $z = [($k = "x")] }; f(); $k }
throws-like { argument() }, X::TypeCheck::Assignment, 'an assignment as a part of an expression';

sub other-type { my Str $k = "a"; my $l; my sub f { ($k, $l) = 5, 6 }; f(); $k }
throws-like { other-type() }, X::TypeCheck::Assignment, 'a Str variable';

sub native { my int $k = 1; my $l; my sub f { ($k, $l) = "x", 6 }; f(); $k }
dies-ok { native() }, 'a native variable';

sub fits { my Int $k = 1; my $l; my sub f { ($k, $l) = 5, 6 }; f(); ($k, $l) }
is-deeply fits(), (5, 6), 'values of the type are stored';

sub nil { my Int $k = 1; my $l = 2; my sub f { ($k, $l) = Nil, Nil }; f(); ($k, $l) }
is-deeply nil(), (Int, Any), 'Nil resets the variable to its type';

sub coerces { my Int() $k = 1; my $l; my sub f { ($k, $l) = "5", "6" }; f(); ($k, $l) }
is-deeply coerces(), (5, "6"), 'a coercion type converts';

# The type is that of the variable written, not of one with its name around
# the call.
sub untyped { my $k = 1; my $l; my sub f { ($k, $l) = "x", 6 }; f(); $k }
sub caller-typed { my Int $k = 1; my $r = untyped(); ($r, $k) }
is-deeply caller-typed(), ("x", 1), 'a typed variable of the caller does not count';

sub default { my Int $k is default(42) = 1; my $l; my sub f { ($k, $l) = Nil, 6 }; f(); $k }
is default(), 42, 'the default of the variable';

{
    my Int $k = 1;
    my $l;
    my &f = { ($k, $l) = "x", 6 };
    throws-like { f() }, X::TypeCheck::Assignment, 'a closure';
}

{
    # The type of a variable with a default.
    my Int $k is default(4);
    my $l;
    sub in-list { ($k, $l) = "x", 6 }
    sub in-array { my @z = (($k = "x"), 1); @z }
    sub in-statement { $k = "x"; 1 }
    throws-like { in-list }, X::TypeCheck::Assignment, 'is default, in a list';
    throws-like { in-array }, X::TypeCheck::Assignment, 'is default, in an expression';
    throws-like { in-statement }, X::TypeCheck::Assignment, 'is default, as a statement';
    is $k, 4, 'and nothing is stored';
    sub right { $k = 5; 1 }
    right;
    is $k, 5, 'a value of the type is';
    sub reset { $k = Nil; 1 }
    reset;
    is $k, 4, 'and Nil brings the default back';
    my Int() $c is default(4);
    sub converts { $c = "12"; 1 }
    converts;
    is-deeply $c, 12, 'a coercion type converts';
}

{
    my $o = 3;
    my Int $k is default(4) := $o;
    $o = "s";
    is $o, 's', 'a bound variable leaves the type of the other one alone';
}

{
    my $o = 50;
    my Int $k is default(4) = 2;
    sub writes { $k = "x"; 1 }
    throws-like { writes }, X::TypeCheck::Assignment, 'the type holds before a rebind';
    $k := $o;
    writes;
    is $o, 'x', 'and not after it';
    my @o = 1, 2;
    $k := @o[0];
    { $k = "y" }();
    is-deeply @o, ["y", 2], 'nor for an element';
}
