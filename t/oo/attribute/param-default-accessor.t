use Test;

# A parameter's default that calls an accessor of the invocant.

plan 52;

class Base {
    has $.w = 3;
    has $.rw is rw = 1;
    has @.items = 1, 2;
    has %.map = a => 1;
    has $.list = (1, 2);
    has $.nothing;
    has Int $.typed = 7;
    method dot(:$t = $.w) { $t }
    method call(:$t = self.w) { $t }
    method pos($t = $.w) { $t }
    method pos2($x, $t = self.w) { "$x $t" }
    method typed-param(Int :$t = $.w) { $t }
    method str-param(Str :$t = $.w) { $t }
    method undef(:$t = $.nothing) { $t }
    method undef-type(:$t = $.typed) { $t }
    method copy(:$t is copy = $.w) { $t++; $t }
    method raw(:$t is raw = self.w) { $t }
    method raw-rw(:$t is raw = self.rw) { $t = $t + 1; $t }
    method store(:$t = $.rw) { $t = 5; $t }
    method item-items(:$t = $.items) { (+$t, $t.WHAT.^name, (1 for $t).elems).join(' ') }
    method self-items(:$t = self.items) { (+$t, $t.WHAT.^name, (1 for $t).elems).join(' ') }
    method array(:@t = @.items) { (+@t, @t.WHAT.^name).join(' ') }
    method array-call(:@t = self.items) { (+@t, @t.WHAT.^name).join(' ') }
    method hash(:%t = %.map) { %t.keys.join(' ') }
    method item-map(:$t = $.map) { $t<a> }
    method item-list(:$t = $.list) { (1 for $t).elems }
    method second(:$a = 4, :$b = $.w) { "$a $b" }
    method both(:$a = $.w, :$b = $a) { "$a $b" }
    method own-name(:$w = $.w) { $w }
    method kept(:$t = $.items) { $t.push(3); +self.items }
}
class Child is Base { has $.w = 'child' }
class Method is Base { method w { 'method' } }
class Calls is Base { method w { callsame() + 100 } }
role Extra { method w { 'mixed in' } }

my $o = Base.new;
for 1..2 -> $round {
    is $o.dot, 3, "\$.w, round $round";
    is $o.call, 3, 'self.w';
    is $o.dot(t => 1), 1, 'given';
    is $o.pos, 3, 'positional';
    is $o.pos2(1), '1 3', 'second positional';
    is $o.typed-param, 3, 'typed parameter';
    is $o.undef, Any, 'an unset attribute';
    is $o.copy, 4, 'is copy';
    is $o.w, 3, 'which leaves the attribute alone';
    is $o.raw, 3, 'is raw';
    is $o.second, '4 3', 'after another default';
    is $o.both, '3 3', 'read by a later default';
    is $o.own-name, 3, 'a parameter named as the attribute';
    is $o.item-items, '2 Array 1', '$.items is one item';
    is $o.self-items, '2 Array 1', 'self.items in a scalar';
    is $o.array, '2 Array', '@.items';
    is $o.array-call, '2 Array', 'self.items for an array parameter';
    is $o.hash, 'a', '%.map';
    is $o.item-map, 1, '$.map';
    is $o.item-list, 1, '$.list is one item';
}
dies-ok { $o.str-param }, 'the value is checked against the type';
dies-ok { $o.store }, 'the parameter is read-only';
is $o.raw-rw, 2, 'a raw one of an rw accessor';
is $o.kept, 3, 'the array is the attribute';

is Child.new.dot, 'child', 'an attribute of a subclass';
is Method.new.dot, 'method', 'a method of a subclass';
is Calls.new.call, 103, 'which may call the accessor';
is ($o but Extra).dot, 'mixed in', 'a method of a mixed-in role';
dies-ok { Base.dot }, 'a type object has no attribute';
is Base.new(w => 8).dot, 8, 'another object';

class Wrapped { has $.w = 3; method dot(:$t = $.w) { $t } }
Wrapped.^find_method('w').wrap(-> | { 'wrapped' });
is Wrapped.new.dot, 'wrapped', 'a wrapped accessor' for 1..2;
