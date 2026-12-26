use Test;

# A list literal holds the container of a variable it is made of, and only the
# value of a readonly one. Each shape is called several times: the first call
# of a block and the later ones run different code.

plan 55;

sub refuses(&store, $what) { dies-ok &store, "$what: refuses a store" }

# Readonly parameters.
{
    my $k = 3;
    my &two   = -> $x { ($x, 2) };
    my &with  = -> $x { ($x, $k) };
    my &place = { ($^x, 2) };
    my &anon  = sub ($x) { ($x, 2) };
    sub named($x) { ($x, 2) }
    for ^3 {
        refuses { two(1)[0] = 5 }, "pointy, call $_";
        refuses { with(1)[0] = 5 }, "pointy with a capture, call $_";
        refuses { place(1)[0] = 5 }, "placeholder, call $_";
        refuses { anon(1)[0] = 5 }, "anonymous sub, call $_";
        refuses { named(1)[0] = 5 }, "sub, call $_";
    }
    my &copy = -> $x is copy { ($x, 2) };
    for ^2 {
        my $l := copy(1);
        $l[0] = 5;
        is-deeply $l.map(*.self).List, (5, 2), "is copy: writable, call $_";
    }
}

# What a readonly parameter holds goes in as one item.
{
    my &w = -> $x { ($x, 2) };
    for ^2 {
        is w([1, 2]).elems, 2, 'an array';
        is w((1, 2)).raku, '($(1, 2), 2)', 'a list';
        is w({ a => 1 }).elems, 2, 'a hash';
        is w((1, 2).Seq).raku, '($((1, 2).Seq), 2)', 'a Seq';
    }
    my $ran = 0;
    my $l := w((1, 2).map({ $ran++; $_ }));
    is $ran, 0, 'a Seq is not read';
    my $b := 5;
    my &rb = -> $x { ($x, $b) };
    for ^2 { refuses { rb(1)[1] = 6 }, 'a captured bound value' }
}

# A captured variable.
{
    my $k = 3;
    my Int $n = 1;
    my &f = -> $x { ($x, $k, $n) };
    my @l = f(1), f(2);
    $k = 4;
    is-deeply @l.map({ .[1] }).List, (4, 4), 'a later store shows in the lists';
    @l[1][1] = 7;
    is $k, 7, 'and a store to the list reaches the variable';
    dies-ok { @l[1][2] = 'a' }, 'of its type';
    # The caller has variables of the same names.
    sub other() {
        my Str $k = 'x';
        my $l := f(1);
        $l[1] = 9;
        $k
    }
    is other(), 'x', "a caller's variable of the name is another one";
    is $k, 9, '...';
    sub made($p) { my &g = { ($_, $p) }; &g }
    my &m = made(5);
    for ^2 { refuses { m(1)[1] = 6 }, 'a captured parameter' }
}

# The topic of a `.map` is the element.
{
    my $k = 3;
    my @a = 1, 2, 3;
    my @l = @a.map({ ($_, $k) });
    @a[0] = 9;
    is @l[0][0], 9, 'a later store to the element shows in the list';
    @l[1][0] = 8;
    is-deeply @a, [9, 8, 3], 'and the other way around';
    my @s = @a.map({ |($_, 1) }).list;
    is-deeply @s, [9, 1, 8, 1, 3, 1], 'slipped';
    my @m = @a.map({ ($_, .succ, "x$_", [$_, 1], $_) });
    @m[2][0] = 5;
    is-deeply @m[2].map(*.self).List, (5, 4, 'x3', [3, 1], 5), 'twice in one list';
    is @a[2], 5, '...';
    my @c = @a.map({ $_ == 5 ?? ($_, 1) !! ($_, 0) });
    @c[2][0] = 6;
    is @a[2], 6, 'in a branch';
    my @o = @a.map({ my @in = (1, 2).map({ ($_, 0) }); ($_, @in.elems) });
    @o[0][0] = 10;
    is @a[0], 10, 'after a map inside the block';
    my @r = (1 .. 3).map({ ($_, $k) });
    refuses { @r[0][0] = 5 }, 'an element of a range';
    my ($p, $q) = 1, 2;
    my @v = ($p, $q).map({ ($_, 0) });
    @v[1][0] = 6;
    is $q, 6, 'a list of variables';
    my %h = a => 1, b => 2;
    for %h.values.map({ ($_, 1) }).list { .[0]++ }
    is-deeply %h, { a => 2, b => 3 }, 'the values of a hash';
    is-deeply ([1, 2], [3]).map({ ($_, .elems) }).List, (([1, 2], 2), ([3], 1)), 'array elements';
}

# The topic of a call is the argument.
{
    my &f = { ($_, 2) };
    my $v = 1;
    for ^2 { f($v)[0]++ }
    is $v, 3, 'a variable';
    for ^2 { refuses { f(1)[0] = 5 }, 'a literal' }
    is-deeply (3, 1, 2).sort({ (-$_, $_) }).List, (3, 2, 1), 'a sort key';
}

# A list with method calls on the topic, in a loop.
{
    my class C {
        has $.v is rw;
        method plus($n) { $!v + $n }
    }
    my @o = (1, 2).map({ C.new(v => $_) });
    my $k = 10;
    is-deeply @o.map({ ($_.v, .plus($k), $k) }).map(*.List.map(*.self).List).List,
        ((1, 11, 10), (2, 12, 10)), 'of a user class';
    my @l = @o.map({ ($_, .v) });
    @l[1][1] = 7;
    is @o[1].v, 7, 'an accessor hands over its container';
    @l[0][0] = 5;
    is @o[0], 5, 'beside the element';
    my @s = <ab cde>;
    my @c = @s.map({ ($_, .chars, .uc) });
    is-deeply @c.map(*.map(*.self).List).List, (('ab', 2, 'AB'), ('cde', 3, 'CDE')), 'strings';
    @c[0][0] = 'z';
    is @s[0], 'z', 'and their containers';
}
