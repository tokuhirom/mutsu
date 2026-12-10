use Test;

# A routine with a `--> Type` whose body ends in a Proxy FETCHes it once: the
# return-type check and the caller read the same value (#20782).

plan 7;

my $n = 0;
my $stored;
class C {
    method p is rw {
        Proxy.new(FETCH => method () { $n++; "f" }, STORE => method ($v) { $stored = $v })
    }
    method q(--> Str) { self.p }
    method r(--> Str) is rw { self.p }
}
my $c = C.new;

sub f(--> Str) { $c.p }
is f(), 'f', 'the value is the FETCHed one';
$n = 0; f();
is $n, 1, 'a sub with a return type FETCHes once';

$n = 0; sub g { $c.p }; g();
is $n, 1, 'a sub without one FETCHes once';

$n = 0; $c.q;
is $n, 1, 'a method with a return type FETCHes once';

$n = 0; my &cl = sub (--> Str) { $c.p }; cl();
is $n, 1, 'an anonymous sub with a return type FETCHes once';

$c.r = 'w';
is $stored, 'w', 'an rw method with a return type still hands back the Proxy';

sub rw-sub(--> Str) is rw { $c.p }
rw-sub() = 'z';
is $stored, 'z', 'an rw sub with a return type still hands back the Proxy';
