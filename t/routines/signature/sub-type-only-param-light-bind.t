use Test;

# A nameless parameter typed with a core type (`multi f(Numeric:D $n, Num)`)
# binds on the light call paths: the type is still checked, and multi
# dispatch on it still picks the right candidate.

plan 15;

proto sub numerical(Numeric:D $n, |) {*}
multi sub numerical(Numeric:D $n, Num) { $n.Num }
multi sub numerical(Numeric:D $n, Rat) { $n.Rat }
multi sub numerical(Numeric:D $n, $working-precision = Num) { 'other' }

my $s = 0e0;
$s += numerical(1 / $_, Num) for 1..50;
is-approx $s, (1..50).map(1 / *).sum, 'repeated calls through the Num candidate';
isa-ok numerical(1 / 3, Num), Num, 'the Num candidate for the Num type object';
isa-ok numerical(0.5e0, Rat), Rat, 'the Rat candidate for the Rat type object';
is numerical(2, Str), 'other', 'another type object reaches the untyped candidate';
is numerical(2), 'other', 'no second argument reaches the defaulted candidate';
isa-ok numerical(2, 1e0), Num, 'a Num value satisfies the nameless Num parameter';

sub only-int(Int, $x) { $x * 2 }
is (^20).map({ only-int($_, $_) }).sum, 380, 'a plain sub with a nameless Int';
is only-int(Int, 5), 10, 'the Int type object binds the nameless Int';
my $str = 'x';
throws-like { only-int($str, 1) }, X::TypeCheck::Binding::Parameter,
    'a Str for the nameless Int still dies';
try only-int($str, 1);
is $!.message, q[Type check failed in binding to parameter '<anon>'; expected Int but got Str ("x")],
    'the error names the parameter <anon>';

sub two(Str, Str) { 'ok' }
is two('a', 'b'), 'ok', 'two nameless parameters';
is (^5).map({ two(~$_, 'b') }).join, 'okokokokok', '... repeatedly';
my $n = 1;
throws-like { two('a', $n) }, X::TypeCheck::Binding::Parameter,
    'the second nameless parameter is checked too';

# A user type that `is Int` (NativeCall's `native size_t is Int`) satisfies
# a nameless or named Int parameter, as an object and as a type object.
class MyInt is Int {}
sub g(Int, $y) { 'g' ~ $y }
my $t = MyInt;
is (^3).map({ g($t, $_) }).join, 'g0g1g2', 'a user Int subtype type object binds a nameless Int';
sub h(Int $x, $y) { $x.^name }
is (^3).map({ h($t, $_) }).join(','), 'MyInt,MyInt,MyInt', '... and a named Int';
