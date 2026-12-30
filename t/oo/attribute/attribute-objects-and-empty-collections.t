use nqp;
use Test;

# The introspection a state copier does per object: the attribute objects of a
# class, their values as containers, and empty collections.

plan 42;

class P { has $.x = 1; has $!y = 2; has @.l; has %.h; has Int $.n is rw = 5; method y { $!y } }
class Q is P { has Str $.s = 'q'; has $.code = { 3 }; has P $.p; }

my $o = Q.new(:x(7), :l(1, 2), :h({ a => 1 }));
my @names = $o.^attributes.map(*.name);
is @names.join(' '), '$!s $!code $!p $!x $!y @!l %!h $!n', 'the attributes of a class and its parent';
is Q.^attributes(:local).map(*.name).join(' '), '$!s $!code $!p', 'and its own';
is (^5).map({ $o.^attributes.map(*.name).join(' ') }).unique.elems, 1, 'the same each time';
ok $o.^attributes[0] === $o.^attributes[0], 'an attribute is one object';
is $o.^attributes.map(*.type.^name).join(' '), 'Str Mu P Mu Mu Positional Associative Int', 'their types';
is $o.^attributes.map({ .has_accessor.Int }).join, '11110111', 'accessors';
is $o.^attributes[7].rw.Int, 1, 'an rw attribute';
is $o.^attributes[3].package.^name, 'P', 'its package';
is Q.^attributes[1].build ~~ Callable, True, 'a default that is code';
{
    my @a = $o.^attributes;
    @a.pop; @a.pop;
    is $o.^attributes.elems, 8, 'the list answered is the caller\'s own';
}

# A class that changes.
{
    class Grow { has $.a }
    is Grow.^attributes.elems, 1, 'before an attribute is added';
    Grow.^add_attribute(Attribute.new(:name('$!b'), :type(Mu), :package(Grow)));
    is Grow.^attributes.map(*.name).join(' '), '$!a $!b', 'and after';
}

# Same-named types in two scopes.
{
    my sub one { my class T { method t { 1 } }; my class H { has T $.v }; H.^attributes[0].type.t }
    my sub two { my class T { method t { 2 } }; my class H { has T $.v }; H.^attributes[0].type.t }
    is (one(), two(), one(), two()).join, '1212', 'a type of the declaring scope';
}
{
    role R[::T] { has T $.v }
    class RI does R[Int] { }
    class RS does R[Str] { }
    is (RI, RS, RI).map(*.^attributes[0].type.^name).join(' '), 'Int Str Int', 'a type a role was given';
}

# The value of an attribute is its container.
sub copy-into($obj, $with) {
    for $obj.^attributes(:local) -> $attribute {
        my $slot := $attribute.get_value($obj);
        if nqp::iscont($slot) { nqp::assign($slot, $with) }
    }
}
class V { has $.a = 1; has $.b is rw = 2; has @.c = 1, 2 }
{
    my $v = V.new;
    copy-into($v, 9);
    is ($v.a, $v.b, $v.c.join).join(' '), '9 9 12', 'assigned through the container';
    $v.b = 4;
    is $v.b, 4, 'which stays the attribute\'s own';
    my $w = V.new;
    copy-into($w, 3) for ^50;
    is ($w.a, $v.a).join(' '), '3 9', 'of one object only';
}
{
    my $v = V.new;
    my $attribute = V.^attributes[1];
    my $plain = $attribute.get_value($v);
    $plain = 50;
    is $v.b, 2, 'a copy of the value is not the container';
    my $name := $attribute.name;
    is $name, '$!b', 'a bound name';
}

# nqp::iscont of variables.
{
    my sub t($p, $q is rw, $c is copy) {
        my $s = 1; my $b := 2; my \term = 3; my $x := $s; my @a = 1, 2; my $e := @a[0];
        my &reads = { $s };
        reads();
        (nqp::iscont($s), nqp::iscont($b), nqp::iscont(term), nqp::iscont($x), nqp::iscont($q),
            nqp::iscont($c), nqp::iscont($e)).join
    }
    my $arg = 1;
    is t(1, $arg, 1), '1001111', 'a variable, bound values, a bound variable, parameters';
    is t(1, $arg, 1), '1001111', 'and again';
    my $r = '';
    for 1, 2 { $r ~= nqp::iscont($_) }
    is $r, '00', 'a topic bound to a value';
    my @l = 1, 2;
    $r = '';
    for @l { $r ~= nqp::iscont($_) }
    is $r, '11', 'and to an element';
}

# Empty collections.
is Hash.new.raku, '{}', 'Hash.new';
is Array.new.raku, '[]', 'Array.new';
{
    my %h = a => 1; my @a = 1, 2;
    my $h = %h.WHAT.new; $h<b> = 2;
    is $h.raku, '${:b(2)}', 'the type of a hash';
    my $a = @a.WHAT.new; $a.push(3);
    is $a.raku, '$[3]', 'of an array';
    my Int %t = a => 1;
    is %t.WHAT.new.^name, 'Hash[Int]', 'of a typed hash';
    my $c := nqp::create(Hash);
    $c<x> = 1; $c<y>++;
    is $c.elems, 2, 'nqp::create(Hash)';
    my $d := nqp::create(Hash);
    is $d.elems, 0, 'is a new one each time';
    my $l := nqp::create(Array);
    $l.push(4);
    is ($l.elems, $l.^name).join(' '), '1 Array', 'nqp::create(Array)';
    is (nqp::create(List).^name, nqp::create(Map).^name).join(' '), 'List Map', 'List and Map';
}
{
    class MyHash is Hash { method new { 'mine' } }
    is MyHash.new, 'mine', 'a subclass with its own new';
    my $t = { a => 1 };
    is $t.WHAT.new(b => 2).raku, '{:b(2)}', 'new with an argument';
    my class Hash { method new { 'local' } }
    is Hash.new, 'local', 'a class named Hash';
}

# A variable bound to a value has no container, also when it is bound again.
{
    my $x := 5;
    my &f = { $x := 6 };
    is nqp::iscont($x), 0, 'bound to a value, a block binds it again';
    f();
    is nqp::iscont($x), 0, 'after that';
    my $y = 1;
    my &g = { $y := 6 };
    is nqp::iscont($y), 1, 'a plain variable a block may bind';
    g();
    is nqp::iscont($y), 0, 'bound to a value there';
    my $z := [1, 2];
    my @seen;
    for ^3 { @seen.push(nqp::iscont($z)); $z := $_ }
    is @seen.join, '000', 'bound again in a loop';
    my ($p, $q) = 1, 2;
    my $r := $p;
    @seen = ();
    for ^2 { @seen.push(nqp::iscont($r)); $r := $q }
    is @seen.join, '11', 'bound to variables';
}
{
    constant $c = 3;
    for $c -> $c is raw { is nqp::iscont($c), 0, 'a constant through a raw parameter' }
}
