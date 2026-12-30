use Test;

plan 26;

# A method that calls the code object in its `&f` parameter, run often enough
# for the specializing tier to take its body.

sub again(&code) { my $last; $last = code() for ^400; $last }
sub plus-one($x) { $x + 1 }

class C {
    has $.n = 10;
    has $.seen = 0;
    method apply(&f, $x) { f($x) }
    method last-param($x, &f) { f($x) }
    method none(&f) { f() }
    method with-attr(&f) { f($!n) }
    method with-accessor(&f) { f(self.n) }
    method counts(&f, $x) { $!seen++; f($x); $!seen }
    method twice(&f, $x) { f(f($x)) }
    method local(&f) { my $y = 1; f($y); $y }
    method element(&f, @a) { f(@a[1]) }
    method spread(&f, @a) { f(|@a) }
    method forward(&f, $x) { self.apply(&f, $x) }
    method two(&f, &g, $x) { g(f($x)) }
    method sum(&f, @l) { my $s = 0; for @l { $s += f($_) }; $s }
    method typed(&f, Int $x --> Int) { f($x) }
    method finder() { self.apply({ return "found $_" }, 2); 'none' }
}
my $o = C.new;

is again({ $o.apply(-> $v { $v + 1 }, 4) }), 5, 'a pointy block';
is again({ $o.apply({ $_ ~ 'x' }, 4) }), '4x', 'a block with $_';
is again({ $o.apply(&plus-one, 4) }), 5, 'a named sub';
is again({ $o.apply(-> $v { $v }, 4) }), 4, 'a block that answers its argument';
is again({ $o.last-param(4, &plus-one) }), 5, 'the last parameter';
is again({ $o.none({ 3 }) }), 3, 'no argument';
is again({ $o.with-attr(&plus-one) }), 11, 'an attribute as the argument';
is again({ $o.with-accessor(&plus-one) }), 11, 'an accessor call as the argument';
is again({ $o.counts(&plus-one, 1) }), 400, 'an attribute stored before the call';
is again({ $o.counts({ $o.none({ 1 }) }, 1) }), 800, 'and seen by the callee';
is again({ $o.twice(-> $v { $v * 3 }, 2) }), 18, 'a call as the argument of a call';
is again({ $o.local({ $_ = 7 }) }), 7, 'a block that writes its argument';
is again({ $o.local(-> $v is rw { $v = 8 }) }), 8, 'an `is rw` parameter';
is again({ $o.local(-> $v { $v }) }), 1, 'a plain one leaves the variable';
is again({ $o.element(&plus-one, [1, 2]) }), 3, 'an element';
my @arr = 1, 2;
again({ $o.element(-> $v is rw { $v = 9 }, @arr) });
is-deeply @arr, [1, 9], 'an element that is written';
is again({ $o.spread(-> $a, $b { $a - $b }, [9, 4]) }), 5, 'the elements of an array';
is again({ $o.forward(&plus-one, 4) }), 5, 'handed on to another method';
is again({ $o.two(&plus-one, { $_ * 10 }, 4) }), 50, 'two code parameters';
is again({ $o.sum(&plus-one, [1, 2, 3]) }), 9, 'in a loop';
is again({ $o.typed(&plus-one, 4) }), 5, 'with a return type';
throws-like { again({ $o.typed({ 'str' }, 4) }) }, X::TypeCheck::Return, 'that the callee breaks';
is again({ $o.finder }), 'found 2', '`return` in a block leaves the method that wrote it';
is again({ (try $o.apply({ die "oops $_" }, 1)) // $!.message }), 'oops 1', 'an exception';
dies-ok { $o.apply(42, 1) }, 'a value that is no code object is refused';
class D is C { method apply(&f, $x) { callsame() + 100 } }
is again({ D.new.apply(&plus-one, 4) }), 105, 'called through `callsame`';
