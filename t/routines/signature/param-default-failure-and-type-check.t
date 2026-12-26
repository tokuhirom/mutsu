use v6;
use Test;

# A default that ends in a Failure, and a default that does not fit its
# parameter, are reported as an argument is (#24150).

plan 36;

sub number-error(&code, Str $what) {
    my $r = (try code());
    is $!.^name, 'X::Str::Numeric', $what;
    nok $r.defined, "... and no value ($what)";
}

{
    sub plain($y = "abc".Int) { $y }
    number-error { plain() }, 'a Failure default returned from a sub';
    sub earlier($x, $y = $x + 1) { $y }
    number-error { earlier("abc") }, 'a default computed from an earlier parameter';
    sub returned($y = "abc".Int) { return $y }
    number-error { returned() }, 'with an explicit return';
    class A { method m($x, $y = $x + 1) { $y } }
    number-error { A.m("abc") }, 'in a method';
    my $block = -> $x, $y = $x + 1 { $y };
    number-error { $block("abc") }, 'in a pointy block';
    multi several($x, $y = $x + 1) { $y }
    number-error { several("abc") }, 'in a multi';
    sub passed($y) { $y }
    number-error { passed("abc".Int) }, 'a Failure passed and returned';
    is passed("abc".Int).defined, False, 'the returned Failure can still be asked';
    is (passed("abc".Int) // 3), 3, '... and replaced';
    sub kept($y) { $y }
    lives-ok { my $held = kept("abc".Int); $held.so }, '... and held in a variable';
}

{
    sub array-default(@y = "abc".Int) { 4 }
    throws-like { array-default() }, X::Str::Numeric, 'a Failure default of an @ parameter throws';
    sub array-param(@y) { 4 }
    throws-like { array-param("abc".Int) }, X::Str::Numeric, '... and so does a passed one';
    sub coerced(Int() $y = "abc".Int) { 4 }
    throws-like { coerced() }, X::Str::Numeric, '... and one that is to be coerced';
    sub text(Str() $y = 42) { $y }
    is-deeply text(), "42", 'a default is still coerced';
}

{
    my $q = "q";
    sub typed(Int $y = $q) { 4 }
    throws-like { typed() }, X::TypeCheck::Binding::Parameter,
        got => 'q', expected => Int, symbol => '$y',
        message => /'in binding to parameter \'$y\'; expected Int but got Str ("q")'/;
    sub defined-only($z, Int:D $y = $z) { 4 }
    throws-like { defined-only(Int) }, X::Parameter::InvalidConcreteness,
        'a type object for `Int:D`';
    subset Big of Int where * > 3;
    sub constrained(Big $y = 2) { 4 }
    throws-like { constrained() }, X::TypeCheck::Binding::Parameter,
        message => /^ 'Constraint type check failed in binding to parameter \'$y\'; expected Big'/;
    sub typed-array(Int @y = [1, 2]) { @y }
    throws-like { typed-array() }, X::TypeCheck::Binding::Parameter,
        message => /'expected Positional[Int] but got Array'/;
    sub typed-hash(Int :%y = {a => 1}) { %y }
    throws-like { typed-hash() }, X::TypeCheck::Binding::Parameter,
        message => /'expected Associative[Int] but got Hash'/;
    sub typed-list(Int @y = Array[Int].new(1, 2)) { @y }
    is-deeply typed-list().List, (1, 2), 'a typed array default binds';
    class Holder { has Int @.a; method m(Int :@y = @!a) { @y.List } }
    is-deeply Holder.new(a => (1, 2)).m, (1, 2), 'so does a typed attribute';
    sub returns-int(Int &y = -> --> Int { 3 }) { y() }
    is returns-int(), 3, 'a callable default is checked by what it returns';
}

sub refused(Str $code, $got, Mu $expected, Str $message) {
    throws-like { $code.EVAL }, X::Parameter::Default::TypeCheck,
        :$got, :$expected, :$message, $message;
}

refused 'sub f(Int $y = "abc") { }', 'abc', Int,
    q[Default value 'abc' will never bind to a parameter of type Int];
refused 'sub f(int $y = 3.5) { }', 3.5, Int,
    q[Default value '3.5' will never bind to a parameter of type Int];
subset Wide of Int where * > 3;
refused 'sub f(Wide $y = "x") { }', 'x', Int,
    q[Default value 'x' will never bind to a parameter of type Int];
throws-like 'sub f(Int $y = Nil) { }', X::Parameter::Default::TypeCheck,
    message => q[Default value 'Nil' will never bind to a parameter of type Int];
throws-like 'sub f(Int $y = Str) { }', X::Parameter::Default::TypeCheck,
    message => q[Default value '(Str)' will never bind to a parameter of type Int];
throws-like 'sub f(Str $y = <a b>) { }', X::Parameter::Default::TypeCheck,
    message => q[Default value '(a b)' will never bind to a parameter of type Str];
lives-ok { 'sub f(Numeric $y = "3") { }'.EVAL }, 'a role is asked only when a call binds the default';
