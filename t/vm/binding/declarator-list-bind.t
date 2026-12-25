use Test;

# `my (...) := RHS` binds RHS as a routine's signature binds its arguments
# (#23638).

plan 25;

sub message(&code) { try code(); $!.message }

throws-like { my (Int $a, Str $b) := ("y", "x") }, X::TypeCheck::Binding::Parameter,
    'a type failure is a binding failure', message => /"parameter '\$a'"/;
throws-like { my Int ($a, $b) := (1, "x") }, X::TypeCheck::Binding::Parameter,
    'the type before the list applies to each variable', message => /"parameter '\$b'"/;
throws-like { my ($a is rw) := (5,) }, X::Parameter::RW, 'a value is refused by `is rw`';
throws-like { my ($a, @b) := (1, 2) }, X::TypeCheck::Binding::Parameter,
    'an `@` variable takes a Positional';

is message({ my ($a, $b) := (1,) }),
    "Too few positionals passed to '<anon>'; expected 2 arguments but got 1", 'arity, in a block';
sub few { my ($a, $b) := (1,) }
is message(&few),
    "Too few positionals passed to 'few'; expected 2 arguments but got 1", 'arity, in a sub';
sub many { my ($a) := (1, 2) }
is message(&many),
    "Too many positionals passed to 'many'; expected 1 argument but got 2", 'too many';
is message({ my ($a, *@r) := 1..5 }),
    "Too few positionals passed to '<anon>'; expected at least 1 argument but got only 0",
    'a Range has no positional parts';

is message({ my ($a, $b) := (1, 2); $a = 5 }), 'Cannot assign to a readonly variable or a value',
    'a variable is readonly';
{
    my (Int $a, $b) := (1, 2);
    is $a.VAR.^name, 'Scalar', 'a typed variable has a container';
}
lives-ok { my ($w, $z) := ($_, { $w }) for 1..2 }, 'a closure over the list, bound twice';

{
    my @z = 1, 2;
    my ($a is rw, $b) := @z;
    $a = 9;
    is-deeply @z, [9, 2], '`is rw` binds the element of an array';
}
{
    my @z = 1, 2;
    my (\a, \b) := @z;
    b = 9;
    is-deeply @z, [1, 9], 'a sigilless name binds the element of an array';
}
{
    my $x = 1;
    my ($a is rw) := ($x,);
    $a = 7;
    is $x, 7, '`is rw` binds the variable of the list';
}
{
    my $x = 1;
    my ($a is copy) := ($x,);
    $a = 7;
    is "$a $x", '7 1', '`is copy` has a container of its own';
}
throws-like { my (\a) := (5,); a = 9 }, X::Assignment::RO, 'a sigilless name is the value';
{
    my ($a, $b = 7) := (1,);
    is $b, 7, 'a default';
}
{
    "ab" ~~ /(.)(.)/;
    my ($a, $b) := $/;
    is "$a$b", 'ab', 'the captures of a Match';
}
{
    my ($a, $b) := gather { take 1; take 2 };
    is $b, 2, 'a Seq';
}

class H {
    my ($p, $q) := (10, 20);
    method sum { $p + $q }
    method store { $p = 3 }
}
is H.sum, 30, 'in a class body';
throws-like { H.store }, X::AdHoc, 'readonly in a method of the class';

role R {
    my ($p, $q) := (10, 20);
    method sum { $p + $q }
}
class C does R { }
class D does R { }
is C.new.sum, 30, 'in a role body';
is D.new.sum, 30, 'in a role body composed twice';

sub outer { my ($a) := (1,); my $r = $a; $r }
{
    my $a = 4;
    outer();
    $a = 5;
    is $a, 5, "a bind does not mark the caller's variable";
}
is message({ my ($a, :$z!) := (1,) }), "Required named argument 'z' not passed",
    'a required name';
