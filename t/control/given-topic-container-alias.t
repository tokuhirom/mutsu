use v6;
use Test;

# `given $x { ... }` / `with $x { ... }` bind `$_` to `$x`'s container, as
# rakudo does: every write through `$_` lands in `$x`, whichever route it
# takes -- a sigilless parameter `$_` is passed to, a closure or a thread that
# captured `$_`, a nested topicalizer, a `when` arm (#19585). Expected values
# are rakudo 2026.11's.

plan 20;

sub bump(\x --> Nil) { x = x + 1 }

sub in-routine() { my $t = 41; given $t { bump($_) }; $t }
is in-routine(), 42, 'a sigilless parameter writes through `$_` inside a routine';

{
    my $t = 41;
    given $t { bump($_) }
    is $t, 42, 'a sigilless parameter writes through `$_` at the mainline';
}

sub twice() { my $t = 1; with $t { bump($_); bump($_) }; $t }
is twice(), 3, '`with`: two writes through the parameter accumulate';

sub assign-then-bump() { my $t = 1; given $t { $_ = 5; bump($_) }; $t }
is assign-then-bump(), 6, 'an assignment and a parameter write compose';

sub closure-writes() { my $t = 1; given $t { my $c = { $_++ }; $c(); $c() }; $t }
is closure-writes(), 3, 'a closure that captured `$_` writes `$x`';

{
    my $t = 1;
    my @c;
    given $t { @c.push: { $_ } }
    $t = 9;
    is @c[0](), 9, 'a closure that captured `$_` sees a later write to `$x`';
}

sub nested() {
    my $t = 1;
    my $u = 10;
    given $t { given $u { bump($_) }; bump($_) }
    "$t $u"
}
is nested(), '2 11', 'nested topicalizers each alias their own variable';

{
    my ($a, $b) = 1, 2;
    given $a { given $b { $_ = 20 }; $_ = 10 }
    is "$a $b", '10 20', 'nested assignments reach each variable';
}

sub in-when() { my $t = 1; given $t { when 1 { bump($_) } }; $t }
is in-when(), 2, 'a `when` arm writes through `$_`';

sub in-thread() {
    my $t = 1;
    given $t { my $th = Thread.start({ bump($_) }); $th.finish }
    $t
}
is in-thread(), 2, 'a thread that captured `$_` writes `$x`';

{
    my $t = 1;
    given $t { $t = 3; is $_, 3, 'a write to `$x` is seen through `$_`' }
}

{
    my $t = 1;
    given $t { is .VAR.name, '$t', '`$_` is `$x`\'s own container' }
}

{
    my Int $t = 1;
    throws-like { given $t { $_ = 'str' } }, X::TypeCheck::Assignment,
        '`$x`\'s type constraint checks an assignment through `$_`';
}

{
    my $t = 1;
    for ^3 { given $t { bump($_) } }
    is $t, 4, 'a topicalizer in a loop aliases the same container each time';
}

{
    my $t = 1;
    my $u := $t;
    given $u { bump($_) }
    is "$t $u", '2 2', 'a `:=` alias of `$x` shares the write';
}

{
    my $t = 1;
    my &f = { given $t { bump($_) } };
    f();
    is $t, 2, 'an outer lexical topic seen from a closure is aliased';
}

{
    my $t = 1;
    sub inner() { given $t { bump($_) } }
    inner();
    is $t, 2, 'an outer lexical topic seen from a sub is aliased';
}

{
    my $t = 1;
    my $r = do given $t { bump($_); $_ };
    is "$t $r", '2 2', '`do given` aliases its topic too';
}

{
    my $t = 1;
    bump($_) given $t;
    is $t, 2, 'the `given` statement modifier aliases its topic';
}

{
    my $t = 1;
    given $t -> $p { }
    is $t, 1, 'a pointy block leaves an unwritten source alone';
}
