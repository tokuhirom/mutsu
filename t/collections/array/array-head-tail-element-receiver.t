use Test;

plan 17;

# `.head` / `.tail` with no arguments on a plain Array, and a method call on
# the element they hand back, repeated so the call site's cache answers.

class Leaf {
    has $.n;
    method get() { $!n * 2 }
    method who() { self.^name ~ ':' ~ $!n }
}

class Holder {
    has @!stack;
    method push($x) { @!stack.push: $x }
    method last-get() { @!stack.elems ?? @!stack.tail.get !! -1 }
    method first-get() { @!stack.head.get }
    method tail-raw() { @!stack.tail }
}

my $h = Holder.new;
$h.push(Leaf.new(n => 1));
$h.push(Leaf.new(n => 5));
my @r = (^20).map({ $h.last-get });
is @r.unique.join(','), '10', 'method on @!stack.tail, repeated';
@r = (^20).map({ $h.first-get });
is @r.unique.join(','), '2', 'method on @!stack.head, repeated';
isa-ok $h.tail-raw, Leaf, 'tail returns the element';

# The receiver class changes at the same site.
class Other { method get() { 'other' } }
my $o = Holder.new;
$o.push(Other.new);
my @mixed = (^6).map({ $_ %% 2 ?? $h.last-get !! $o.last-get });
is @mixed.join(','), '10,other,10,other,10,other', 'site sees two classes';

# head/tail of a local array, and their containers.
my @a = 1, 2, 3;
is @a.head, 1, 'head of a local array';
is @a.tail, 3, 'tail of a local array';
@a.tail = 30;
is @a.join(','), '1,2,30', 'tail hands back the element container';
@a.head = 10;
is @a.join(','), '10,2,30', 'head hands back the element container';
for @a.tail { $_++ }
is @a.join(','), '10,2,31', 'for over tail aliases the element';

my @e;
is-deeply @e.head, Nil, 'head of an empty array';
is-deeply @e.tail, Nil, 'tail of an empty array';

my @lazy = lazy 1..*;
is @lazy.head, 1, 'head of a lazy array';
throws-like { @lazy.tail }, Exception, 'tail of a lazy array still dies';

my @shaped[3] = <a b c>;
is @shaped.tail, 'c', 'tail of a shaped array';

my @objs = Leaf.new(n => 3);
is (^5).map({ @objs.tail.get }).unique.join(','), '6', 'method on a local tail';
is @objs.tail.who, 'Leaf:3', 'self inside the method is the instance';

# `--> Map:D` (a builtin aggregate return type) is still checked.
class R { method m(--> Map:D) { 42 } }
throws-like { R.new.m for ^3 }, X::TypeCheck::Return, 'aggregate return type is checked';
