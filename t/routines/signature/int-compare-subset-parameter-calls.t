use Test;

# A parameter typed by a subset of one integer comparison. Each call is
# repeated, so that the fast paths see it.

subset Pos of Int where * > 0;
subset Small of Int where { $_ <= 10 };
subset Num3 of Numeric where * >= 3;
subset Named of Str where *.chars > 2;

sub p(Pos $x)           { $x }
sub pd(Pos:D $x)        { $x }
sub sm(Small $x, $y)    { $x + $y }
sub n3(Num3 $x)         { $x }
sub nm(Named $x)        { $x }
sub ui(UInt $x)         { $x }
class C {
    method p(Pos $x)    { $x }
    method s(Small $x, Pos $y) { $x * $y }
    method nn(Pos :$x)  { $x }
}
my $c = C.new;
my ($str, $rat, $type) = "1", 1.5, Str;
my &b = -> Pos $x { $x };

for ^4 {
    is p(1), 1, 'a value of the subset';
    dies-ok { p(0) }, 'the predicate refuses';
    dies-ok { p($str) }, 'the base type refuses';
    dies-ok { p($rat) }, 'a Rat is no Int';
    is p(10**30), 10**30, 'a big integer';
    is p(True).^name, 'Bool', 'a Bool that satisfies it';
    dies-ok { p(False) }, 'and one that does not';
    is pd(2), 2, ':D';
    is sm(10, 1), 11, 'a block predicate';
    dies-ok { sm(11, 1) }, '... refuses';
    is n3(3), 3, 'a subset of Numeric given an Int';
    is n3(3.5), 3.5, '... a Rat';
    is n3(3e0), 3e0, '... a Num';
    dies-ok { n3(2) }, '... and refuses';
    is nm("abc"), "abc", 'another kind of predicate';
    dies-ok { nm("ab") }, '... refuses';
    is ui(0), 0, 'UInt';
    dies-ok { ui(-1) }, '... refuses';
    is $c.p(5), 5, 'a method';
    dies-ok { $c.p(-5) }, '... refuses';
    is $c.s(3, 4), 12, 'two in a method';
    dies-ok { $c.s(3, 0) }, '... the second refuses';
    is $c.nn(x => 7), 7, 'a named one';
    dies-ok { $c.nn(x => 0) }, '... refuses';
    is b(8), 8, 'a block';
    dies-ok { b(-8) }, '... refuses';
    throws-like { p(0) }, X::TypeCheck::Binding::Parameter, 'the exception';
}

# One call site given values on both sides.
is (3, -1, 4, 0, "x", 5).map({ (try p($_)) // 'no' }).join(' '), '3 no 4 no no 5', 'one site';

# The caller's variable is read through its container.
{
    my $v = 3;
    my @a = 4, -4;
    is (p($v), p(@a[0])).join(' '), '3 4', 'containers' for ^3;
    dies-ok { p(@a[1]) }, '... are checked too' for ^3;
    $v = -3;
    dies-ok { p($v) }, 'a new value of the variable is checked';
}

# A type object is asked about, and does not compare.
dies-ok { p($type) }, 'another type object' for ^2;

# Two subsets of the same name in different scopes.
sub one { my subset S of Int where * > 5; sub f(S $x) { $x }; f(@_[0]) }
sub two { my subset S of Int where * < 5; sub f(S $x) { $x }; f(@_[0]) }
for ^3 {
    is one(6), 6, 'the first scope';
    dies-ok { one(4) }, '... refuses';
    is two(4), 4, 'the second scope';
    dies-ok { two(6) }, '... refuses';
}

# A predicate that uses a comparison the program declares.
{
    my subset Odd of Int where { $_ > 0 && $_ % 2 };
    sub o(Odd $x) { $x }
    is o(3), 3, 'two conditions' for ^3;
    dies-ok { o(4) }, '... refuse' for ^3;
}

done-testing;
