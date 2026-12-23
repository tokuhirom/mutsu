use Test;

# `.List` on a `.map`/`.grep` nothing has read is a List that runs the
# callback as it is read (#23156), and every reader of such a List pulls it
# first instead of taking it for an empty one.

plan 44;

sub m { (1, 2).map(* + 1).List }

{
    my $n = 0;
    my $l = (1, 2, 3).map({ $n++; $_ }).List;
    is $n, 0, '.List runs no callback';
    is $l[0], 1, 'reading an element answers it';
    is $n, 1, '... and runs the callback up to it';
    ok $l[1]:exists, ':exists answers for a later element';
    is $n, 2, '... and runs the callback up to it';
    is $l.elems, 3, '.elems counts them all';
    is $l.join(','), '1,2,3', 'the List can be read again';
    is $n, 3, '... without running the callback again';
}

{
    my @c = 1, 2;
    ok @c.map({ m() }).List eqv ((2, 3), (2, 3)), 'eqv reads nested Lists';
    ok { a => m() } eqv { a => (2, 3) }, 'eqv reads a List in a Hash';
    ok [m(),] eqv [(2, 3),], 'eqv reads a List in an Array';
    nok (m(),) eqv ((2, 4),), 'eqv still tells a difference';
    is-deeply (m() cmp (2, 3)), Same, 'cmp reads the List';
    is-deeply ((m(), 1) cmp ((2, 3), 1)), Same, 'cmp reads a nested List';
    is-deeply (m(), (1, 2).List).sort.List, ((1, 2), (2, 3)), 'sort compares the elements';
}

{
    sub zen($l) { my @o; @o.push($_) for $l<>; @o }
    is-deeply zen(m()), [2, 3], '$l<> on a parameter iterates the elements';
    sub named(:$l!) { my @o; @o.push($_) for $l[]; @o }
    is-deeply named(l => m()), [2, 3], '$l[] on a named parameter does too';
    sub plus(+@a) { @a }
    is-deeply plus(m()), [2, 3], '+@a takes the elements into an Array';
    multi two([$a, $b]) { 'two' }
    multi two($a) { 'other' }
    is two(m()), 'two', 'a sub-signature candidate matches the elements';
    sub flat-in(*@a) { @a }
    is-deeply flat-in(m()), [2, 3], '*@a flattens the List';
}

{
    is-deeply m().Seq, (2, 3).Seq, '.Seq is a Seq';
    is-deeply m().clone, (2, 3), '.clone is a List';
    is m().fmt('%d', ','), '2,3', '.fmt with a separator';
    is (1, 2).map(* + 1).cache.fmt('%d', ','), '2,3', '.fmt with a separator on a cached Seq';
    is-deeply m().Array, [2, 3], '.Array has the elements';
    is ~m(), '2 3', 'the List stringifies';
}

# An empty subscript interpolates the whole value.
{
    my $l = (2, 3);
    is "$l[]", '2 3', '"$l[]" on a List';
    is "$l<>", '2 3', '"$l<>" on a List';
    my $a = [2, 3];
    is "$a[]x", '2 3x', '"$a[]" on an Array';
    my $h = { a => 1 };
    is "$h{}", "a\t1", '"$h{}" on a Hash';
    is "$l.[]", '2 3', '"$l.[]" on a List';
}

{
    my $died = 0;
    my $l = (1, 2).map({ die 'boom' if $_ == 2; $_ }).List;
    is $l[0], 1, 'an element before the failing one is readable';
    throws-like { $l.elems }, X::AdHoc, message => 'boom';
    throws-like { ((1,).map({ die 'eqv-boom' }).List,) eqv ((1,),) }, X::AdHoc, message => 'eqv-boom';
}

# Assigning the array anew gives it new storage: a List still to be read
# keeps the old elements, while an in-place change is seen.
{
    my @a = 1, 2, 3;
    my $l = @a.map({ $_ * 10 }).List;
    @a = 7, 8;
    is-deeply $l, (10, 20, 30), 'a List keeps the elements an assignment replaced';
    my @b = 1, 2, 3;
    my $m = @b.grep(* > 1).List;
    @b .= grep(* < 2);
    is-deeply $m, (2, 3), '... for .grep and .=';
    my @c = 1, 2, 3;
    my $n = @c.map({ $_ * 10 }).List;
    @c.push(4);
    is-deeply $n, (10, 20, 30, 40), 'a push is seen';
    my @d = 1, 2, 3;
    my $o = @d.map({ $_ * 10 }).List;
    is $o[0], 10, 'one element read';
    @d = 7, 8;
    is-deeply $o, (10, 20, 30), '... and the rest are the old ones too';
    my @e = 1, 2, 3;
    my $p = @e.grep(* > 1).map({ $_ * 10 }).List;
    @e = 7, 8;
    is-deeply $p, (20, 30), '... through a chain';
}
{
    my class C {
        has @.x is rw;
        method l { my $l = @!x.map({ $_ * 10 }).List; $l }
        method w { my $r = self.l; @!x .= grep(* > 5); $r }
    }
    is-deeply C.new(x => [1, 2, 3]).w, (10, 20, 30), '... of an attribute';
    my $c = C.new(x => [1, 2, 3]);
    my $r = $c.l;
    $c.x = 7, 8;
    is-deeply $r, (10, 20, 30), '... assigned through its accessor';
}

# A store into an element of an unread List an AT-KEY method returned.
{
    my class H {
        method AT-KEY($k) {
            my $l = (1, 2).map(-> $v {
                Proxy.new(
                    FETCH => method () { $v },
                    STORE => method ($) { X::Assignment::RO.new(value => $v).throw },
                )
            }).List;
            $l
        }
    }
    my class I { method AT-KEY($k) { my $l = (1, 2).map({ $_ }).List; $l } }
    throws-like { H.new<a>[0] = 5 }, X::Assignment::RO, 'a store into a Proxy element is refused';
    throws-like { I.new<a>[0] = 5 }, X::Assignment::RO, '... and into a bare one';
}
