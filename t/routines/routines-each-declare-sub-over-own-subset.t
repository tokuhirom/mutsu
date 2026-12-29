use Test;

# Two routines that each declare a `my subset S` (or a variable) and a `sub f`
# of the same text: every `f` means the names of its own routine (#25475).

plan 16;

sub big {
    my subset S of Int where * > 5;
    sub f(S $x) { $x }
    f(@_[0])
}
sub small {
    my subset S of Int where * < 5;
    sub f(S $x) { $x }
    f(@_[0])
}
is big(6), 6, 'the first routine checks its own subset';
is small(4), 4, 'the second one its own';
is big(7), 7, 'and the first again';
dies-ok { small(6) }, 'a value of the other subset is refused';
dies-ok { big(4) }, 'in both';

sub is-big {
    my subset S of Int where * > 5;
    sub f($x) { $x ~~ S }
    f(@_[0])
}
sub is-small {
    my subset S of Int where * < 5;
    sub f($x) { $x ~~ S }
    f(@_[0])
}
is-deeply (is-small(4), is-big(6), is-big(4), is-small(6)),
    (True, True, False, False), 'a smartmatch in the body';

sub outer {
    my $k = 1;
    sub f() { $k }
    inner() ~ f()
}
sub inner {
    my $k = 2;
    sub f() { $k }
    &f()
}
is outer(), '21', 'called as &f() while the other routine runs';

sub outer-args {
    my $k = 1;
    sub f($x) { $x + $k }
    inner-args() ~ '/' ~ f(4)
}
sub inner-args {
    my $k = 2;
    sub f($x) { $x + $k }
    f(4) ~ '-' ~ &f(5)
}
is outer-args(), '6-7/5', 'with an argument';
is inner-args(), '6-7', 'and on its own';

sub writes {
    my $k = 1;
    sub f() { $k++ }
    also-writes();
    &f();
    $k
}
sub also-writes {
    my $k = 10;
    sub f() { $k++ }
    &f();
    $k
}
is (writes(), also-writes()).join(' '), '2 11', 'a write reaches its own variable';

# The unit declares the same names as well.
{
    use MONKEY-SEE-NO-EVAL;
    is EVAL(q:to/CODE/), 'True True False True', 'over a sub and a subset of the unit';
        subset S of Int where * > 5;
        sub f($x) { $x ~~ S }
        sub two { my subset S of Int where * < 5; sub f($x) { $x ~~ S }; f(4) }
        (two(), f(6), f(4), two()).join(' ')
        CODE
    is EVAL(q:to/CODE/), 'True True False', 'a block over a sub and a subset of the unit';
        subset B of Int where * > 5;
        sub f($x) { $x ~~ B }
        my @r;
        { my subset B of Int where * < 5; sub f($x) { $x ~~ B }; @r.push: f(4) }
        @r.push: f(6), f(4);
        @r.join(' ')
        CODE
}

# The candidates of a routine that declares a subset end with its call.
sub cands-one {
    my subset S of Int where * > 5;
    multi c(S $x) { '1s' }
    multi c($x)   { '1o' }
    c(4)
}
sub cands-two {
    my subset S of Int where * < 5;
    multi c(S $x) { '2s' }
    multi c($x)   { '2o' }
    c(6)
}
is (cands-one(), cands-two(), cands-one()).join(' '), '1o 2o 1o', 'candidates over a subset of their routine';

# What outlives the call still reaches the routines of the body.
sub gives-type {
    sub ok($x) { $x < 5 }
    my subset S of Int where { ok($_) }
    S
}
my \Small = gives-type();
is (4 ~~ Small, 6 ~~ Small).join(' '), 'True False', 'a returned subset calls a sub of its body';

my @kept;
sub keeps-closure {
    sub ok($x) { $x < 5 }
    my subset S of Int where { ok($_) }
    @kept.push: { $_ ~~ S };
    1
}
keeps-closure();
is (@kept[0](4), @kept[0](6)).join(' '), 'True False', 'a kept closure checks against such a subset';

sub gives-sub {
    sub ok($x) { $x < 5 }
    my subset S of Int where &ok;
    sub g(S $x) { $x }
    &g
}
is gives-sub()(4), 4, 'a returned sub has a parameter of such a subset';
