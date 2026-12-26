use Test;

plan 11;

sub outer(::T $x) {
    my sub inner(T $y) { $y.^name }
    inner($x)
}
is outer(42), 'Int', 'nested sub signature sees the outer type capture';
is outer('hello'), 'Str', 'the capture resolves separately for each call';

sub outer-multi(::T $x) {
    my multi sub inner(T $y) { $y.^name }
    inner($x)
}
is outer-multi(42), 'Int', 'a nested multi signature sees the outer capture';

sub outer-deep(::U $x) {
    my sub middle {
        my sub inner(U $y) { $y.^name }
        inner($x)
    }
    middle()
}
is outer-deep('hello'), 'Str', 'the capture crosses another nested sub';

sub outer-return(::R $x) {
    my sub inner(R $y --> R) { $y }
    inner($x)
}
is outer-return(42), 42, 'a nested return type sees the outer capture';

throws-like { EVAL 'sub unrelated(T $x) { $x }' }, X::Parameter::InvalidType,
    'the capture is not visible in an unrelated signature';

# The body of the nested sub is compiled once for all the calls of the outer
# one, and `T` is another type in each of them.
sub outer-named(::T $x) {
    my sub inner(T $y, *%z) { $y.^name ~ %z.elems }
    inner($x, :a)
}
is (outer-named(42), outer-named('hello'), outer-named(43)).join(' '), 'Int1 Str1 Int1',
    'a nested sub with a named slurpy takes the type of each call';

sub outer-callframe(::T $x) {
    my sub inner(T $y) { my $frame = callframe; $y.^name }
    inner($x)
}
is outer-callframe(42), 'Int', 'a nested sub that uses callframe, first call';
is outer-callframe('hello'), 'Str', '... and a call with another type';

sub refuses(::T $x, $other) {
    my sub inner(T $y, *%z) { 'taken' }
    inner($other)
}
is refuses(1, 2), 'taken', 'a value of the captured type is taken';
dies-ok { refuses('a', 2) }, '... and one of the type of an earlier call is not';
