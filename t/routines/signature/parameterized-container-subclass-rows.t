use v6;
use Test;

# The type parameters of a class that inherits a parametric container, and of
# a container type written with its arguments (#23190).

plan 28;

class L is Array { }
class M is Hash { }
class LI is Array[Int] { }

{
    my $l = L[Int].new(1, 2);
    is $l.of.^name, 'Int', 'L[Int].new.of';
    is L[Int].of.^name, 'Int', 'L[Int].of on the type object';
    is $l.^name, 'L[Int]', 'its class name keeps the argument';
    throws-like { $l.push('x') }, X::TypeCheck, 'an element of another type is refused';
    ok $l ~~ Positional[Int], 'it does Positional[Int]';
    nok $l ~~ Array[Int], 'it is no Array[Int]';
    is LI.new(1).of.^name, 'Int', 'a class that inherits Array[Int]';
    throws-like { LI.new.push('x') }, X::TypeCheck, 'which checks its elements too';
}

{
    my $m = M[Int, Str].new;
    is $m.of.^name, 'Int', 'M[Int, Str].new.of';
    is $m.keyof.^name, 'Str', 'M[Int, Str].new.keyof';
    is M[Int].of.^name, 'Int', 'M[Int].of on the type object';
    throws-like { M[Int].new<a> = 'x' }, X::TypeCheck, 'a value of another type is refused';
    is M[Int].new<a>.raku, 'Int', 'a missing value is the type';
}

{
    my %h is M[Int];
    is %h.of.^name, 'Int', 'my %h is M[Int]';
    throws-like { %h<b> = 'x' }, X::TypeCheck, 'which checks its values';
    my Int %i is M;
    is %i.^name, 'M[Int]', 'my Int %h is M names M[Int]';
    my @a is L[Int] = 1, 2;
    throws-like { @a.push('x') }, X::TypeCheck, 'my @a is L[Int]';
}

{
    sub takes(M[Int] $x) { $x.of.^name }
    is takes(M[Int].new), 'Int', 'M[Int] as a parameter type';
}

{
    constant K = Array;
    my K[Int] $x .= new(1);
    is $x.^name, 'Array[Int]', 'arguments written on a constant alias';
    is $x[0], 1, 'and it is usable';
}

{
    is Array[Int:D].new[0].raku, 'Int:D', 'a missing element of Array[Int:D].new';
    my Int:D @a;
    is @a[0].raku, 'Int', 'a missing element of my Int:D @a';
}

throws-like 'Array[Int, Str]', Exception,
    message => /'Too many positionals'/, 'too many type arguments';

{
    my $t = Hash[Int].new;
    is $t.of.^name, 'Int', 'Hash[Int].new';
    is Hash[Int, Str].new.keyof.^name, 'Str', 'Hash[Int, Str].new.keyof';
    is Array[Int].of.^name, 'Int', 'Array[Int].of';
    is Array[Int].new.^name, 'Array[Int]', 'Array[Int].new.^name';
    is L.new.of.^name, 'Mu', 'an unparameterized subclass';
}
