use Test;

# #20128: rakudo gives a plain `$` parameter a read-only Scalar only when its
# nominal type relates to Iterable (`Mu`, `Any`, `Cool`, `List`, ...). Any
# other parameter binds the value itself, so `.VAR` answers the value and an
# assignment is "Cannot assign to an immutable value". Checked against rakudo.

plan 18;

sub typed(Int $a) { $a.VAR.^name }
is typed(4), 'Int', 'an Int parameter holds the value';
my $v = 4;
is typed($v), 'Int', '... for a variable argument too';
multi typed-multi(Int $a) { $a.VAR.^name }
is typed-multi(4), 'Int', '... and in a multi candidate';
class M { method m(Int $x) { $x.VAR.^name } }
is M.m(3), 'Int', '... and in a method';

is (sub (Str $a) { $a.VAR.^name })('x'), 'Str', 'a Str parameter';
is (sub (Numeric $a) { $a.VAR.^name })(4), 'Int', 'a builtin role (Numeric)';
is (sub (Pair $a) { $a.VAR.^name })((a => 1)), 'Pair', 'a Pair parameter';
is (sub (Callable $a) { $a.VAR.^name })(sub { }), 'Sub', 'a Callable parameter';
is (sub (Str(Any) $a) { $a.VAR.^name })(4), 'Str', "a coercion's target type";
is (sub (Positional $x) { $x.VAR.^name })([1, 2]), 'Array', 'a Positional parameter';

is (sub ($a) { $a.VAR.^name })(4), 'Scalar', 'an untyped parameter keeps its Scalar';
is (sub (Any $a) { $a.VAR.^name })(4), 'Scalar', 'an Any parameter keeps its Scalar';
is (sub (Cool $a) { $a.VAR.^name })(4), 'Scalar', 'a Cool parameter keeps its Scalar';
is (sub (List $a) { $a.VAR.^name })((1, 2)), 'Scalar', 'a List parameter keeps its Scalar';

sub assign(Int $a) { $a = 5 }
throws-like { assign(4) }, Exception, message => 'Cannot assign to an immutable value',
    'assigning to it is an immutable-value error';
sub untyped-assign($a) { $a = 5 }
throws-like { untyped-assign(4) }, Exception,
    message => 'Cannot assign to a readonly variable or a value',
    '... an untyped one is a readonly variable';

sub same(Int $x) { my $y := $x; $x =:= $y }
ok same(4), 'a binding of it is the same value';
sub grow(Positional $x) { $x.push(3); $x.elems }
is grow([1, 2]), 3, 'a Positional parameter still reaches the caller\'s Array';
