use Test;

# What a `:=` checks (#25073).

plan 28;

{
    my constant B = $ = True; B = False;
    is B, False, 'a constant that holds a container';
}
{
    class W does Associative[Any, Int] { method AT-KEY($k) { 42 } }
    my %h{Int} := W.new;
    is %h{1}, 42, 'an object that does the role binds to a keyed hash';
    my %c{Cool} := W.new;
    is %c{1}, 42, 'and to one with a wider key type';
    throws-like { my %s{Str} := W.new }, X::TypeCheck::Binding, 'but not to one with another key type';
    class V does Associative[Int] { method AT-KEY($k) { 42 } }
    my Int %v := V.new;
    is %v<a>, 42, 'an element type alone';
    throws-like { my Str %s := V.new }, X::TypeCheck::Binding, 'another element type';
}
{
    my Int(Str) $x = 5;
    my $rat = 4.5;
    throws-like { $x := $rat }, X::TypeCheck::Binding, 'a value of neither type of a coercion';
    throws-like { $x := Nil }, X::TypeCheck::Binding, 'Nil';
    my $any;
    throws-like { $x := $any }, X::TypeCheck::Binding, 'Any';
    my $str = "7";
    $x := $str;
    is-deeply $x, "7", 'a value of the source type is bound as it is';
    $str = "8";
    is-deeply $x, "8", 'with its container';
    { my $inner = 4.5; throws-like { $x := $inner }, X::TypeCheck::Binding, 'from a block'; }
}
{
    my Int(Str) $x = 5;
    my $c = { $x := "4" };
    $c();
    is-deeply $x, "4", 'a closure that binds converts nothing';
    sub f(Array() $x is copy) { $x := 4.5; $x }
    is f((1, 2)), 4.5, 'any value for a coercion from Any';
    sub g(Int(Str) $x is copy) { $x := 4.5; $x }
    dies-ok { g("3") }, 'a parameter';
    sub h(Int $x is copy) { $x := "a"; $x }
    throws-like { h(3) }, X::TypeCheck::Binding, 'a parameter of a plain type';
    sub i(Int $x is copy) { $x := 7; $x }
    is i(3), 7, '... which takes a value of its type';
    my &c = -> Int $x is copy { my $y = "a"; $x := $y; $x };
    throws-like { c(3) }, X::TypeCheck::Binding, 'a parameter of a block, bound to a variable';
}
{
    class A {
        has Int $.x;
        has Int(Str) $.c;
        has Int:D $.d = 1;
        method bind-x($v) { my $s = $v; $!x := $s; $s = 9; $!x }
        method bind-param($v) { $!x := $v }
        method bind-c($v) { my $s = $v; $!c := $s; $!c }
        method bind-d($v) { my $s = $v; $!d := $s }
        method bind-nil { $!x := Nil }
        method bind-element(@a) { $!x := @a[0]; $!x++ }
    }
    is A.new.bind-x(3), 9, 'an attribute is bound to the variable';
    throws-like { A.new.bind-x("a") }, X::TypeCheck::Binding, 'an attribute checks a variable';
    throws-like { A.new.bind-param("a") }, X::TypeCheck::Binding, 'and a parameter';
    is-deeply A.new.bind-c("4"), "4", 'an attribute of a coercion type';
    throws-like { A.new.bind-c(4.5) }, X::TypeCheck::Binding, 'and a value it does not take';
    throws-like { A.new.bind-d(Int) }, X::TypeCheck::Binding, 'a type object for a :D attribute';
    throws-like { A.new.bind-nil }, X::TypeCheck::Binding, 'Nil for a typed attribute';
    my @a = 1, 2;
    A.new.bind-element(@a);
    is-deeply @a, [2, 2], 'an element';
    throws-like { A.new.bind-element(["a"]) }, X::TypeCheck::Binding, 'an element of another type';
    class D { has $.u; method m { my $s = 1; $!u := $s; $s = 2; $!u } }
    is D.new.m, 2, 'an untyped attribute';
}
