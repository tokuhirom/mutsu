use Test;

# A `Proxy` handed to something that keeps a value of its own is read there:
# later writes go to the copy, and what is restored is what the Proxy read.

plan 45;

my $s = 3;
my $p := Proxy.new(FETCH => { $s }, STORE => -> $, $v { $s = $v });
sub p is rw { $p }
class O { method m is rw { $p } }
my $o = O.new;
my @a = 1, 2;
@a[1] := $p;
my %h;
%h<k> := $p;

# temp and let
{ temp @a[1] = 4; is $s, 4, 'temp of an element writes through its Proxy' }
is $s, 3, '... and the value comes back';
{ temp %h<k> = 4; is $s, 4, 'temp of a hash entry writes through its Proxy' }
is $s, 3, '... and the value comes back';
{ temp $o.m = 4; is $s, 4, 'temp of a method call writes through the Proxy' }
is $s, 3, '... and the value comes back';
{ let @a[1] = 4; Nil }
is $s, 3, 'let of an element restores through its Proxy';

# is copy
{
    sub c($x is copy, :$z) { $x += 1; $x }
    is c($p), 4, 'a sub copies what the Proxy reads';
    is $s, 3, '... and does not write through it';
    my &b = -> $x is copy { $x = 9 };
    b(p());
    is $s, 3, 'a block copies it';
    sub n(Int :$x is copy) { $x = 9; $x }
    is n(x => $p), 9, 'a typed named parameter copies it';
    is $s, 3, '... and does not write through it';
    class M {
        method pos($x is copy) { $x = 9 }
        method named(:$x is copy) { $x = 9 }
    }
    M.pos(@a[1]);
    is $s, 3, 'a method copies it';
    M.named(x => %h<k>);
    is $s, 3, 'a named parameter of a method copies it';
    sub d($x is copy = p()) { $x = 9 }
    d();
    is $s, 3, 'a default value is copied';
}
for @a[1] -> $x is copy { $x = 9 }
is $s, 3, 'for with an `is copy` parameter';
for $p, 1 -> $x is copy, $y is copy { $x = 9; $y = 9 }
is $s, 3, 'for with two of them';
($p, 1).map(-> $x is copy { $x = 9 }).sink;
is $s, 3, 'map';
($p, 1).grep(-> $x is copy { $x = 9 }).sink;
is $s, 3, 'grep';

# A read-only parameter is read once, when it is bound.
{
    sub r(:$x) { $s = 5; $x }
    is r(x => $p), 3, 'a named parameter keeps the value it was given';
    $s = 3;
    class R {
        method pos($x) { $s = 5; $x }
        method named(:$x) { $s = 5; $x }
    }
    is R.pos($p), 3, 'a parameter of a method';
    $s = 3;
    is R.named(x => $p), 3, 'a named parameter of a method';
    $s = 3;
}

# So is the parameter of a loop.
{
    my @seen;
    for @a[1] -> $x { $s = 10; @seen.push($x) }
    is @seen, 3, 'for over an element';
    $s = 3;
    @seen = ();
    for @a[1], 2 -> $x, $y { $s = 10; @seen.push($x) }
    is @seen, 3, 'for with two parameters';
    $s = 3;
    for @a[1] <-> $x { $x = 7 }
    is $s, 7, 'a writable parameter still writes through the Proxy';
    $s = 3;
}

# A slurpy array has containers of its own.
{
    sub f(*@r) { @r[0]++; @r }
    is-deeply f(p(), 1), [4, 1], 'a slurpy holds what the Proxy read';
    is $s, 3, '... and does not write through it';
}

# A list assignment reads its values before the first store.
{
    my ($x, $y) = 1, 2;
    ($x, p()) = (p(), $x);
    is $x, 3, 'a swap with a Proxy: the variable';
    is $s, 1, '... and the Proxy';
    $s = 3;
    my @b = 1, 2;
    (p(), @b[0]) = (@b[0], p());
    is @b[0], 3, 'a swap with an element';
    is $s, 1, '... and the Proxy';
}

# A FETCH that fails, one that answers a junction, and the object itself.
{
    my $bad := Proxy.new(FETCH => method () { die "no" }, STORE => method ($v) { });
    sub flat(*@a) { @a.elems }
    sub one(+@a) { @a.elems }
    class S {
        method flat(*@a) { @a.elems }
        method one(+@a) { @a.elems }
        method lol(**@a) { @a.elems }
    }
    my &block = -> *@a { @a.elems };
    for { flat($bad) }, { flat(1, $bad) }, { one($bad) }, { block($bad) },
        { S.flat($bad) }, { S.one($bad) }, { S.lol($bad, 2) } -> &call {
        throws-like &call, X::AdHoc, 'a slurpy lets the error of a FETCH out', message => 'no';
    }

    my $any := Proxy.new(FETCH => method () { 1 | 2 }, STORE => method ($v) { });
    sub untyped($x) { "s$x" }
    sub typed(Int $x) { "s$x" }
    sub named(:$x) { "s$x" }
    is untyped($any).gist, 'any(s1, s2)', 'a junction that a FETCH answers threads the call';
    is typed($any).gist, 'any(s1, s2)', 'also with a type';
    is named(x => $any).gist, 'any(s1, s2)', 'and a named argument';

    my $s = 2;
    my $p := Proxy.new(FETCH => method () { $s }, STORE => method ($v) { $s = $v });
    sub object(:$x) { $x ~~ Proxy }
    ok object(x => $p.VAR), 'a named parameter takes the Proxy object that .VAR answers';
    sub object-copy(:$x is copy) { $x ~~ Int }
    ok object-copy(x => $p.VAR), 'a copy of it is what it reads';

    my class Renamed { method m(:y($x)) { my $before = $x; $s = 7; ($before, $x) } }
    is Renamed.m(y => $p), '2 2', 'a renamed parameter of a method reads it once';
    $s = 2;
    my &renamed = -> :y($x) { my $before = $x; $s = 7; ($before, $x) };
    is renamed(y => $p), '2 2', 'and one of a pointy block';
}
