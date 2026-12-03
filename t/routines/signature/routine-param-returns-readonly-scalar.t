use Test;

# A sub, method or block whose value is one of its plain scalar parameters
# hands out that parameter's own read-only Scalar, a fresh one per call
# (#17094; the block form is #17134). A parameter whose nominal type cannot
# hold an Iterable (`Int $k`) is bound to the bare value, so it returns the
# value. Every expected value was checked against rakudo.

plan 30;

sub s($k) { $k }
my $v = 3;
is s(1).VAR.^name, 'Scalar', 'a sub tail hands out a Scalar';
is s($v).VAR.^name, 'Scalar', 'also for a variable argument';
ok !(s($v) =:= s($v)), 'two calls hand back distinct containers';
ok !(s($v) =:= $v), 'the container is not the caller variable';
is s($v), 3, 'it holds the argument value';
{
    my $r := s($v);
    throws-like { $r = 5 }, X::AdHoc,
        message => 'Cannot assign to a readonly variable or a value',
        'assigning through it is refused';
    is $v, 3, 'the caller variable is unchanged';
}

sub sr($k) { return $k }
is sr(1).VAR.^name, 'Scalar', '`return $k` hands out a Scalar too';
sub sq($k) { if True { return $k } }
is sq(1).VAR.^name, 'Scalar', 'also from a nested `return`';

class C { method m($k) { $k } }
is C.m(1).VAR.^name, 'Scalar', 'a method tail hands out a Scalar';
is (sub ($k) { $k })(1).VAR.^name, 'Scalar', 'an anonymous sub does too';

sub o($k?) { $k }
is o(1).VAR.^name, 'Scalar', 'an optional parameter';
is (-> $k = 5 { $k })().VAR.^name, 'Scalar', 'a defaulted parameter';
is (-> $k where * > 0 { $k })(1).VAR.^name, 'Scalar', 'a `where` parameter';

# The nominal type decides: types a List could be (Mu, Any, Cool) and the
# Iterable types itemize; every other type binds the value itself.
is (-> Any $k { $k })(1).VAR.^name, 'Scalar', 'an Any parameter';
is (-> Mu $k { $k })(1).VAR.^name, 'Scalar', 'a Mu parameter';
is (-> Cool $k { $k })(1).VAR.^name, 'Scalar', 'a Cool parameter';
is (-> Any:D $k { $k })(1).VAR.^name, 'Scalar', 'an Any:D parameter';
is (-> List $k { $k })((1, 2)).VAR.^name, 'Scalar', 'a List parameter';
sub t(Int $k) { $k }
is t(1).VAR.^name, 'Int', 'an Int parameter returns the value';
is (-> Int $k { $k })(1).VAR.^name, 'Int', 'also in a block';
is (-> Str:D $k { $k })('a').VAR.^name, 'Str', 'a Str:D parameter';
is (-> Positional $k { $k })([1]).VAR.^name, 'Array', 'a Positional parameter';

# The Scalar itemizes a list argument, so it iterates as one item.
my @seen;
for s((1, 2)) { @seen.push($_) }
is @seen.elems, 1, 'a returned list iterates once';
my @x = s((1, 2)), s((3, 4));
is @x.elems, 2, 'and stores as one element';
is ((1, 2), (3, 4)).map(-> $k { $k }).flat.elems, 2, 'a .map block keeps its items';
is ((1, 2), (3, 4)).map({ $_ }).flat.elems, 4, 'the topic block does not itemize';

sub u($k) { $k + 0 }
is u(1).VAR.^name, 'Int', 'a computed tail is a value';
sub sh($k) { { my $k = 7; } ; $k }
is sh(1), 1, 'a nested redeclaration leaves the parameter readable';
is s(1) + 1, 2, 'the Scalar reads as its value';
