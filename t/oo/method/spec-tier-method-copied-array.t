# `@x is copy` as a positional method parameter: every call owns its Array,
# whether the body runs compiled (ADR-22739), on a lean frame or on the
# general binder.
use Test;
plan 33;

class Copies {
    has $.n = 0;
    method id($x) { $x }
    method push-one(@x is copy) { my $k = self.id(1); @x.push($k); @x }
    method store(@x is copy) { my $k = self.id(7); @x[0] = $k; @x.join(',') }
    method refill(@x is copy) { my %h = p => self.id([8, 9]); @x = |%h<p>; @x.join(',') }
    method assign(@x is copy) { my $k = self.id(3); @x = $k, 4; @x.elems }
    method read(@x is copy) { my $k = self.id(0); @x[$k] + 1 }
    method second($a, @x is copy, :$m = 2) { my $k = self.id($a); @x.push($k * $m); @x.join(',') }
    method pass(@x is copy) { my $k = self.id(1); self.push-one(@x).elems + @x.elems + $k }
    method closes(@x is copy) { my $k = self.id(1); my &f = { @x.push($k) }; f(); f(); @x.elems }
    method dies(@x is copy) { my $k = self.id(1); @x.push($k); die 'boom' if @x.elems > 2; @x.elems }
    method item(@x is copy) { my $k = self.id(0); @x.elems + $k }
    method effect(@x is copy) { $!n++; @x = |self.id((5, 6)); @x.push($!n); @x.elems }
}

my $o = Copies.new;
my @a = 1, 2;

# Past the point where a hot body is compiled.
sub hot(&c) { my $r; $r = c() for ^300; $r }

is hot({ $o.push-one(@a).join(',') }), '1,2,1', 'push reaches the copy';
is @a.join(','), '1,2', '... and not the caller';
is hot({ $o.store(@a) }), '7,2', 'an element store reaches the copy';
is @a.join(','), '1,2', '... and not the caller';
is hot({ $o.refill(@a) }), '8,9', '@x = |%h<p> refills the copy';
is @a.join(','), '1,2', '... and not the caller';
is hot({ $o.assign(@a) }), 2, 'a list assignment';
is @a.join(','), '1,2', '... and not the caller';
is hot({ $o.read(@a) }), 2, 'a body that only reads';
is hot({ $o.second(5, @a) }), '1,2,10', 'after another positional';
is hot({ $o.second(5, @a, :m(3)) }), '1,2,15', 'with a named argument after it';
is hot({ $o.second(:m(3), 5, @a) }), '1,2,15', 'with a named argument first';
is hot({ $o.pass(@a) }), 6, 'the copy passed on is copied again';
is hot({ $o.closes(@a) }), 4, 'a closure over the copy';
is @a.join(','), '1,2', 'the caller is untouched';
is hot({ $o.effect(@a) }), 3, 'a body with an attribute store before the refill';
is $o.n, 300, '... runs the store once per call';

is $o.push-one((1, 2)).join(','), '1,2,1', 'a List argument becomes an Array';
is $o.push-one([]).join(','), '1', 'an empty Array';
is $o.push-one((1, 2).Seq).join(','), '1,2,1', 'a Seq argument';
is $o.item($(1, 2)), 2, 'an itemized List';
is $o.item([[1, 2],]), 1, 'a nested Array';

my Int @t = 1, 2;
is $o.push-one(@t).join(','), '1,2,1', 'a typed Array argument';
is @t.join(','), '1,2', '... is untouched';

{
    my Int @x = 1, 2;
    is $o.push-one(@a).elems, 3, 'a typed variable of the same name in the caller';
    is $o.push-one(<a b>).join(','), 'a,b,1', '... does not constrain the copy';
}

my $r1 = $o.push-one(@a);
my $r2 = $o.push-one(@a);
$r1.push(99);
is $r2.join(','), '1,2,1', 'two calls return two Arrays';

throws-like { $o.dies(@a) }, X::AdHoc, message => 'boom', 'a body that dies';
is @a.join(','), '1,2', '... leaves the caller alone';
dies-ok { $o.read() }, 'a missing argument';

# `with` on an attribute that holds an object or only its type.
class Inner { method v { 5 } }
class Outer {
    has Inner $.in is rw;
    method id($x) { $x }
    method m(@x is copy) { my $r = 1; with $!in { $r = $!in.v }; $r + self.id(@x[0]) }
}
is hot({ Outer.new(in => Inner.new).m(@a) }), 6, 'with on an object';
is hot({ Outer.new.m(@a) }), 2, 'with on a type object';
class Odd { method defined { True }; method v { 9 } }
class Holder { has Odd $.in; method id($x) { $x }; method m() { my $r = 1; with $!in { $r = self.id(9) }; self.id($r) } }
is hot({ Holder.new.m }), 9, 'a class with its own defined answers for its type object';
