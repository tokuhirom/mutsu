# Whether a routine may take the light named-call plan is decided from its
# compiled shape once and remembered on the routine. These calls repeat the
# same winners many times and mix routines that do and do not qualify, so a
# verdict leaking between routines (or a clone answering from the original)
# would show up as a wrong binding or a missed error.
use Test;

plan 12;

multi f(Int :$a!)          { "int $a" }
multi f(Str :$a!)          { "str $a" }
multi f(:$a!, :$b!)        { "two $a $b" }

my @got;
for ^200 -> $i {
    @got.push: f(a => $i);
    @got.push: f(a => "s$i");
    @got.push: f(a => $i, b => $i + 1);
}
is @got[0], 'int 0', 'first Int named call';
is @got[1], 'str s0', 'first Str named call';
is @got[2], 'two 0 1', 'first two-named call';
is @got[597], 'int 199', 'last Int named call';
is @got[598], 'str s199', 'last Str named call';
is @got[599], 'two 199 200', 'last two-named call';

# A routine with `is rw` never takes the light plan; its neighbour does.
my $box = 1;
multi g(:$x! is rw) { $x = $x + 1 }
multi g(Int :$y!)   { $y * 2 }
for ^50 { g(x => $box) }
is $box, 51, 'is rw named param still writes back after repeated calls';
is (^50).map({ g(y => $_) }).sum, 2450, 'light neighbour binds every call';

# A missing required named keeps failing after the verdict is cached.
sub h(Int :$n!) { $n + 1 }
is h(n => 1), 2, 'required named bound';
for ^20 { h(n => $_) }
my %none; throws-like { h(|%none) }, Exception, 'missing required named still dies after warm calls';

# A wrapped routine is a clone; it answers from its own shape.
sub k(:$v = 3) { $v * 10 }
is k(), 30, 'default named before wrap';
&k.wrap(-> |c { callsame() + 1 });
is k(v => 2), 21, 'wrapped routine binds the named argument';
