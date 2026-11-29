use Test;

# The construction kernel (one plan per class shape and named-argument key
# sequence) has to build exactly what the general constructors build, for
# `.new` and for `self.bless`, on the first call and on every replay.

plan 39;

class P { has $.x; has $.y = 7; has @.a; has %.h; has Str $.s; has Int $.n = 3 }

for ^3 -> $i {
    my $p = P.new(x => $i, a => [1, 2], h => { k => $i });
    is $p.x, $i, "provided scalar ($i)";
    is $p.y, 7, "literal default ($i)";
    is-deeply $p.a, [1, 2], "provided array ($i)";
    is $p.h<k>, $i, "provided hash ($i)";
    ok $p.s === Str, "typed seed ($i)";
}

{
    my $p = P.new(y => 1);
    my $q = P.new(y => 2);
    $p.a.push(5);
    is $q.a.elems, 0, 'each instance gets its own empty array';
    $p.h<z> = 1;
    is $q.h.elems, 0, 'each instance gets its own empty hash';
    is $p.y, 1, 'a provided value overrides the literal default';
}

{
    my @src = 1, 2;
    my $p = P.new(a => @src);
    $p.a.push(3);
    is @src.elems, 2, 'a provided array is copied';
    my $n = P.new(x => [1, 2]);
    is $n.x.elems, 2, 'an array given to a scalar attribute stays one item';
    is $n.x.WHAT.^name, 'Array', 'and is the Array';
}

{
    my $p = P.new(x => Nil);
    ok $p.x === Any, 'Nil resets a scalar to its default';
    throws-like { P.new(s => 42) }, X::TypeCheck::Assignment,
        'a value failing the attribute type dies';
    my $ok = P.new(s => 'str');
    is $ok.s, 'str', 'a matching typed value is stored';
    my $u = P.new(unknown => 1, x => 2);
    is $u.x, 2, 'an unknown named argument is ignored';
    ok !$u.^attributes.first(*.name eq '$!unknown'), 'and makes no attribute';
}

class Q {
    has $.v;
    has @.r;
    has %!meta;
    method new(*%_) { self.bless(|%_, :meta(%_)) }
    submethod TWEAK(:%!meta, :@!r) { @!r = @!r.map(* * 2) }
    method meta { %!meta }
}

for ^3 -> $i {
    my $q = Q.new(v => $i, r => [1, 2]);
    is $q.v, $i, "bless: provided scalar ($i)";
    is-deeply $q.r, [2, 4], "bless: TWEAK ran on the attributive param ($i)";
}

{
    my $q = Q.new(v => 1);
    is $q.meta<v>, 1, 'bless: the private attribute comes from TWEAK';
    is $q.r.elems, 0, 'bless: an unprovided array attribute is empty';
}

class R { has $.x is required; has $.y }
{
    is R.new(x => 1).x, 1, 'a provided required attribute';
    throws-like { R.new(y => 1) }, X::Attribute::Required,
        'an unprovided required attribute still dies';
}

class S is P { has $.z = 'zz' }
{
    my $s = S.new(x => 1, z => 'q');
    is $s.x, 1, 'subclass: parent attribute';
    is $s.z, 'q', 'subclass: own attribute';
    is $s.y, 7, 'subclass: parent default';
}
