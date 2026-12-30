use Test;

# `Nil` stored through an accessor, an `is rw` answer or a sigilless name is
# stored as `@a = Nil` and `%h = Nil` store it.

plan 17;

class C {
    has @.l;
    has %.h is rw;
    method m is rw { @!l }
    method g is rw { %!h }
    method bind-l(\v) { @!l := v }
    method bind-h(\v) { %!h := v }
}

{
    my %i = a => 1;
    my $o = C.new;
    $o.bind-h(%i);
    throws-like { $o.h = Nil }, X::Hash::Store::OddNumber, 'an accessor of a bound hash';
    is-deeply %i, {a => 1}, 'the hash is left alone';
    throws-like { $o.g = Nil }, X::Hash::Store::OddNumber, 'an is rw method';
    is-deeply %i, {a => 1}, 'the hash is left alone';
}
{
    my Int %i = a => 1;
    my $o = C.new;
    $o.bind-h(%i);
    throws-like { $o.h = Nil }, X::Hash::Store::OddNumber, 'a typed hash';
    is %i<a>, 1, 'the typed hash is left alone';
}
{
    my %i = a => 1;
    my \x = %i;
    throws-like { x = Nil }, X::Hash::Store::OddNumber, 'a sigilless name of a hash';
    is-deeply %i, {a => 1}, 'the hash is left alone';
}
{
    my @i is default(5) = 1, 2;
    my $o = C.new;
    $o.bind-l(@i);
    $o.m = Nil;
    is-deeply @i.List, (5,), 'an array with a default';
    $o.m = 1, Nil;
    is-deeply @i.List, (1, 5), 'a Nil among values';
}
{
    my $o = C.new(l => (1, 2));
    $o.m = Nil;
    is-deeply $o.l.List, (Any,), 'a plain array';
}
{
    my Int @i = 1, 2;
    sub f is rw { @i }
    f() = Nil;
    is-deeply @i.List, (Int,), 'a typed array';
    my \x = @i;
    @i = 1, 2;
    x = Nil;
    is-deeply @i.List, (Int,), 'a sigilless name of a typed array';
    x = Nil, 3;
    is-deeply @i.List, (Int, 3), 'a Nil among values';
}
{
    my int @i = 1, 2;
    sub f is rw { @i }
    dies-ok { f() = Nil }, 'a native array refuses Nil';
}
{
    my $s = [1, 2];
    my \x = $s;
    x = Nil;
    is-deeply $s, Any, 'a sigilless name of a scalar resets the scalar';
}
{
    my %h = a => 1;
    sub f is rw { %h }
    f() = ();
    is %h.elems, 0, 'an empty list empties the hash';
}
