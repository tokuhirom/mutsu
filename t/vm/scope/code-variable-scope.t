use v6;
use Test;

# A `&name` is in scope where it is declared and nowhere else: a call `name()`
# and a reference `&name` outside do not compile (#25252).

plan 30;

sub refused(Str $code, Str $what) {
    throws-like { EVAL $code }, X::Undeclared::Symbols, $what;
}

refused 'sub f(&cb) { cb(1) }; cb(2)', 'a `&` parameter of a sub';
refused 'my $x = -> &cb { cb(1) }; cb(2)', 'a `&` parameter of a pointy block';
refused 'my $x = { &^cb(1) }; cb(2)', 'a `&^` placeholder';
refused 'for () -> &cb { cb(1) }; cb(2)', 'a `&` loop variable';
refused 'if 0 -> &cb { cb(1) }; cb(2)', 'the `&` variable of an `if`';
refused 'if 0 -> &cb { } else { cb(1) }', 'the `&` variable of an `if`, in its `else`';
refused '{ my &f = { 1 } }; say &f', 'a reference to a `my &f` of a block';
refused '{ constant &f = { 1 } }; f()', 'a call of a `constant &f` of a block';
refused '{ our &f = { 1 } }; f()', 'a call of an `our &f` of a block';
refused '{ sub f { 1 } }; say &f', 'a reference to a sub of a block';
refused '{ my regex r { a } }; say &r', 'a reference to a regex of a block';

# What stays in scope.
my @seen;
-> &c, $x = c(5) { @seen.push: $x }({ $_ + 1 });
is-deeply @seen, [6], 'a later parameter calls an earlier one in its default';
is (for (my &g = { 3 }) -> &c { c() }), 3, 'a loop variable, in the body';
is g(), 3, 'a variable declared in what a loop runs over is in scope after it';
is (if { $_ * 2 } -> &c { c(4) }), 8, 'the variable of an `if`, in its block';
sub evals(&c) { EVAL 'c(2)' }
is evals({ $_ + 1 }), 3, 'an EVAL in the routine sees its `&` parameter';
class WithCode { my &f = { 7 }; method code { &f } }
is WithCode.code.(), 7, 'a `my &f` of a class body, in a method';
class Nested { do { my method pm { 9 }; method m { self.&pm } } }
is Nested.m, 9, 'a lexical method of a nested block, in a method beside it';
module Exports { constant &twice is export = { $_ * 2 }; our &thrice is export = { $_ * 3 } }
import Exports;
is twice(4) ~ &thrice(4), '812', 'exported code variables';
sub makes(&c) { -> $x { c($x) } }
is makes({ $_ + 1 })(4), 5, 'a closure over a `&` parameter';

# A closure in a default calls an earlier `&` parameter.
sub in-block(&c, $d = { c(2) }) { $d() }
is in-block({ $_ + 1 }), 3, 'a block in a default';
sub in-pointy(&c, :$d = -> { c(2) }) { $d() }
is in-pointy({ $_ + 1 }), 3, 'a pointy block in the default of a named parameter';
sub in-sub(&c, $d = sub { &c(2) }) { $d() }
is in-sub({ $_ + 1 }), 3, 'a sub in a default, calling `&c`';
sub nested(&c, $d = { { c(2) }() }) { $d() }
is nested({ $_ + 1 }), 3, 'a block in a block in a default';
sub outer-one($x) { 100 }
sub hides(&outer-one, $d = { outer-one(2) }) { $d() }
is hides({ $_ + 1 }), 3, 'the parameter hides a sub of the same name';
class M { method m(&c, $d = { c(2) }) { $d() } }
is M.m({ $_ + 1 }), 3, 'in a method';
is (-> &c, $d = { c(5) } { $d() })({ $_ + 1 }), 6, 'in a pointy block';
is in-block({ $_ + 1 }) + in-block({ $_ + 5 }), 10, 'each call has its own';
sub raw-default(&c, $d is raw = { c(2) }) { $d() }
is raw-default({ $_ + 1 }), 3, 'in the default of a raw parameter';
sub mapped(&c, $d = (1, 2).map({ c($_) })) { $d.join(',') }
is mapped({ $_ + 1 }), '2,3', 'in a block that a default passes on';
