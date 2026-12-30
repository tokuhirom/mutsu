use Test;

plan 52;

# `my \x = $_`, `my $x := @a[1]`, `my $z := $!p`: the name stands for the
# container of the element, the topic or the attribute.
sub outcome(&code) { (try { code(); 'stored' }) // $!.^name }
constant TYPE = 'X::TypeCheck::Assignment';

{
    my @a = 1..3;
    is @a.map({ my \x = $_; x++; x }).join(' '), '2 3 4', 'a term for the topic of a .map';
    is @a.join(' '), '2 3 4', 'stores into the element';
    is @a.map({ my $x := $_; $x *= 2; $_ }).join(' '), '4 6 8', 'the topic follows a variable bound to it';
    is @a.join(' '), '4 6 8', 'and so does the element';
    is @a.map({ my \x = $_; $_ = 4; x }).join(' '), '4 4 4', 'the term follows the topic';
    is @a.map({ my \x = $_; x =:= $_ }).join(' '), 'True True True', 'being the same container';
    is @a.map({ my $x := $_; $x =:= $_ }).join(' '), 'True True True', 'also with a variable';
}
{
    my @a = 1..3;
    is (^3).map({ my \x = @a[$_]; x += 1; x }).join(' '), '2 3 4', 'a term for an element';
    is @a.join(' '), '2 3 4', 'stores into it';
    my %h = a => 1, b => 2;
    is <a b>.map({ my \x = %h{$_}; x = 9; %h{$_} }).join(' '), '9 9', 'a value of a hash';
    is <c d>.map({ my \x = %h{$_}; x = 5; %h{$_} }).join(' '), '5 5', 'a key that is not there yet';
    is (^2).map({ my \x = @a[$_]; @a[$_] = 0; x }).join(' '), '0 0', 'a term follows the element';
}
is (1, 2).map({ my \x = $_; outcome({ x = 3 }) ne 'stored' }).join(' '), 'True True', 'an item of a list is no container';
is (1, 2).map({ my $x := $_; outcome({ $x = 3 }) ne 'stored' }).join(' '), 'True True', 'nor for a variable';
{
    my @a = 1..3;
    for @a { my \x = $_; x = x * 2 }
    is @a.join(' '), '2 4 6', 'the topic of a for loop';
    for @a { my $x := $_; $x = $x + 1 }
    is @a.join(' '), '3 5 7', 'also through a variable';
    my @r;
    for @a -> $p { my $x := $p; @r.push: outcome({ $x = 5 }) ne 'stored' }
    is @r.join(' '), 'True True True', 'a readonly parameter stays readonly';
    @r = ();
    for 5..6 { my \x = $_; @r.push: outcome({ x = 5 }) ne 'stored' }
    is @r.join(' '), 'True True', 'so does an item of a range';
    given @a[1] { my \x = $_; x = 50 }
    is @a.join(' '), '3 50 7', 'the topic of a given';
    my $w = 1;
    given $w { my $x := $_; $x = 2; $_ = $x + 1 }
    is $w, 3, 'and of a given of a variable';
}
{
    sub kept(@b) { my @r; for @b { my \x = $_; my &c = { x }; $_++; @r.push(c()) }; @r }
    is kept([1, 2, 3]).join(' '), '2 3 4', 'a closure reads the element through the term';
    is kept([1, 2, 3]).join(' '), '2 3 4', 'in every call';
}

# Each on an array of its own: once an element has a container, later binds find it.
{
    my Int @i = 1, 2;
    is @i.map({ my \x = $_; outcome({ x = 'a' }) }).join(' '), TYPE ~ ' ' ~ TYPE, 'the element type of an array';
}
{
    my Int @i = 1, 2;
    is @i.map({ my $x := $_; outcome({ $x = 'a' }) }).join(' '), TYPE ~ ' ' ~ TYPE, 'with a variable';
}
{
    my Int @i = 1, 2;
    is (^2).map({ my \x = @i[$_]; outcome({ x = 'a' }) }).join(' '), TYPE ~ ' ' ~ TYPE, 'of an element';
}
{
    my Int @i = 1, 2;
    my @r;
    for @i { my \x = $_; @r.push: outcome({ x = 'a' }) }
    is @r.join(' '), TYPE ~ ' ' ~ TYPE, 'in a for loop';
}
{
    my Int %h = a => 1;
    is <a>.map({ my \x = %h{$_}; outcome({ x = 'a' }) }).join, TYPE, 'of a hash';
}
{
    my @d is default(42) = 1, 2;
    is @d.map({ my \x = $_; x = Nil; x }).join(' '), '42 42', 'the default of an array';
}
{
    my @d is default(42) = 1, 2;
    is (^2).map({ my \x = @d[$_]; x = Nil; x }).join(' '), '42 42', 'of an element';
}
{
    my @d is default(42) = 1, 2;
    for @d { my \x = $_; x = Nil }
    is @d.join(' '), '42 42', 'in a for loop';
}
{
    my @n = [1, 2], [3, 4];
    is @n.map({ my \x = $_; x.elems }).join(' '), '2 2', 'an element that is an array';
    is @n.map({ my \x = $_; x.push(5); x[2] }).join(' '), '5 5', 'can be changed';
    is (^2).map({ my \x = @n[$_]; (x, 1).flat.elems }).join(' '), '2 2', 'and stays one item';
}

class P {
    has $.v is rw = 3;
    has $!p = 4;
    has Int $!t = 1;
    has Int @!l = 1, 2;
    method through-variable() { my $z := $!p; $z = 7; $z ~ $!p }
    method through-term() { my \z = $!p; z = 8; $!p++; z ~ $!p }
    method typed() { my \z = $!t; outcome({ z = 'x' }) }
    method typed-variable() { my $z := $!t; outcome({ $z = 'x' }) }
    method followed() { my $z := $!v; self.change; $z }
    method change() { $!v = 42 }
    method store($new) { my \z = $!v; z = $new; $!v }
    method captured() { my \z = $!v; my &c = { z = 77 }; c(); $!v }
    method items() { @!l.map({ my \x = $_; outcome({ x = 'a' }) }).unique.join }
    method item() { my \x = @!l[0]; outcome({ x = 'a' }) }
    method two() { my $a := $!v; my $b := $a; $b = 5; $!v }
}
is (^5).map({ P.new.through-variable }).unique.join, '77', 'a variable bound to an attribute';
is (^5).map({ P.new.through-term }).unique.join, '99', 'a term';
is (^5).map({ P.new.typed }).unique.join, TYPE, 'the type of the attribute';
is (^5).map({ P.new.typed-variable }).unique.join, TYPE, 'with a variable';
is (^5).map({ P.new.followed }).unique.join, '42', 'a store of another method';
is (^5).map({ P.new.store(6) }).unique.join, '6', 'a store through a term';
is (^5).map({ P.new.captured }).unique.join, '77', 'a closure that stores through the term';
is (^5).map({ P.new.items }).unique.join, TYPE, 'the element type of an array attribute';
is (^5).map({ P.new.item }).unique.join, TYPE, 'of one element';
is (^5).map({ P.new.two }).unique.join, '5', 'a variable bound to the variable';
my $o = P.new;
is (^3).map({ $o.through-variable }).join(' '), '77 77 77', 'one object asked again';
is (^3).map({ my $q = P.new; $q.store($_); $q.v }).join(' '), '0 1 2', 'objects of their own';

# A term that code reaches by its name.
sub write-rw(:$p! is rw) { $p = 5 }
sub write-raw(:$p! is raw) { $p = 6 }
sub relay-rw() { my $t = 1; my \a = $t; write-rw :p(a); $t }
sub relay-raw() { my $t = 1; my \a = $t; write-raw p => a; $t }
is (^5).map({ relay-rw }).unique.join, '5', 'a term passed to a named `is rw` parameter';
is (^5).map({ relay-raw }).unique.join, '6', 'to a named `is raw` parameter';
class Body { my $w = 1; my \z = $w; $w = 5; method m { z }; method s { z = 8; $w } }
is Body.m, 5, 'a term of a class body read by a method';
is Body.s, 8, 'and stored to';
{
    my @a = 1, 2, 3;
    my @c = @a.map({ my $x := $_; -> { $x++ } });
    @c[1]();
    is @a.join(' '), '1 3 3', 'a closure of a .map block stores through its variable';
}
{
    my $z = 1;
    sub bump { $z = $z + 1; $z }
    sub shadowing($p) { my $z := $p; bump() ~ $z }
    is (^3).map({ shadowing(9) }).join(' '), '29 39 49', 'a callee keeps the variable the bind shadows';
}
sub with-type($o) { my \T = $o.WHAT; my \U = $o; (^2).map({ 1 ~~ T }).join(' ') ~ ' ' ~ U }
is (^3).map({ with-type(4) }).unique.join, 'True True 4', 'a term for a type';
