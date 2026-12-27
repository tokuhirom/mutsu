use Test;

# `my method f` is a routine of the scope it is written in (#24973), as `my
# sub f` is.

plan 19;

sub make() { my method made() { self + 1 }; &made }
is make()(3), 4, 'the value outlives the routine';
throws-like 'sub g() { my method f() { 1 }; &f }; g(); f(1)', X::Undeclared::Symbols,
    'the name does not outlive a routine';
throws-like '{ my method f() { 1 } }; f(1)', X::Undeclared::Symbols, 'nor a block';
throws-like 'if 1 { my submethod f() { 1 } }; f(1)', X::Undeclared::Symbols,
    'nor the block of an if, for a submethod';
throws-like 'class A { my method f() { 1 } }; f(A)', X::Undeclared::Symbols,
    'nor the body of a class';

sub shadowed { 9 }
{
    my method shadowed() { 1 }
    is shadowed(2), 1, 'an inner one hides a sub of the program';
}
is shadowed(), 9, 'which is back after the block';

sub first-of-two { my method f() { self + 1 }; 3.&f }
sub second-of-two { my method f() { self + 2 }; 3.&f }
is-deeply (first-of-two, second-of-two, first-of-two), (4, 5, 4), 'two routines, a method each';

sub adder($x) { my method f() { self + $x }; &f }
my $three = adder(3);
my $five = adder(5);
is-deeply ($three(1), $five(1)), (4, 6), 'each value keeps the variables of its call';

sub early { my $early = f(1); my method f() { self + 1 }; $early }
is early, 2, 'a call ahead of the declaration';

sub factorial($n) {
    my method fact { self < 2 ?? 1 !! self * (self - 1).&fact }
    $n.&fact
}
is factorial(5), 120, 'it can call itself';

{
    my method named($invocant: $x) { $invocant + $x + self }
    is 3.&named(4), 10, 'self beside a named invocant';
    is &named.^name, 'Method', 'a Method';
    is &named.name, 'named', 'with its name';
    my submethod sub-named { 1 }
    is &sub-named.^name, 'Submethod', 'a Submethod';
}

class Host {
    has $!x = 4;
    method through { my method inner { $!x + 1 }; self.&inner }
    method refused { my method inner { 1 }; 3.&inner }
}
is Host.new.through, 5, 'one in a method reads the attributes of the object';
throws-like { Host.new.refused }, X::TypeCheck::Binding::Parameter, 'and takes only an object of the class';
is Host.^methods(:local).map(*.name).grep('inner').elems, 0, 'the class has no such method';

my $declared = my method in-expression { self * 2 };
is-deeply ($declared(2), in-expression(3)), (4, 6), 'a declaration in an expression';
