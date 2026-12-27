# `@objects».name` and `@objects.join` where the elements are objects: the
# accessor read, the user method and the user `Str` answer as `$object.name`.
use Test;

plan 27;

class P {
    has $.a is rw;
    has @.l;
    has $.elems = 42;
    has $!hidden = 7;
    has $.calls = 0;
    method twice { $!calls++; $!a * 2 }
    method two-of { slip $!a, $!a }
    method Str { "P($!a)" }
    method boom { die "boom $!a" if $!a == 2; $!a }
    method seq { (1, 2).map(* + $!a) }
}

my @p = (1..3).map: { P.new(a => $_, l => [$_, $_ + 1]) };

is-deeply (@p».a).List, (1, 2, 3), 'accessor';
isa-ok @p».a, Array, 'over an Array an Array';
isa-ok @p.List».a, List, 'over a List a List';
is-deeply (@p».l).map(*.elems).List, (2, 2, 2), 'array accessor stays one element';
is-deeply (@p».twice).List, (2, 4, 6), 'user method';
is-deeply (@p».calls).List, (1, 1, 1), 'each method ran once';
is-deeply (@p».two-of).List, (1, 1, 2, 2, 3, 3), 'a Slip result slips';
is-deeply (@p».elems).List, (42, 42, 42), 'an accessor with the name of a list method';
is-deeply (@p».seq)».List.List, ((2, 3), (3, 4), (4, 5)), 'a Seq result';
throws-like { @p».boom }, X::AdHoc, message => 'boom 2', 'an exception passes through';
throws-like { @p».hidden }, X::Method::NotFound, 'a private attribute has no accessor';

my @seen = @p».a;
@seen[0] = 99;
is @p[0].a, 1, 'the results are values';

is-deeply ([@p[0], [@p[1], @p[2]]]».a).raku, [1, [2, 3]].raku, 'nested lists are walked';
is-deeply (%(x => @p[0], y => @p[1])».a), %(x => 1, y => 2), 'the values of a hash';

my $x := @p[1];
is-deeply (@p».a).List, (1, 2, 3), 'an element in a shared container';
$x = P.new(a => 20);
is-deeply (@p».a).List, (1, 20, 3), 'after a store through it';

class Q is P { method a { 'q' } }
is-deeply (P.new(a => 5), Q.new(a => 6), 7)».Str.List, ('P(5)', 'P(6)', '7'), 'mixed elements';
is-deeply (P.new(a => 5), Q.new(a => 6))».a.List, (5, 'q'), 'a method over an inherited accessor';

class It does Iterable { has $.a = 'it'; method iterator { (P.new(a => 8), P.new(a => 9)).iterator } }
is-deeply (It.new,)».a.List.flat.elems, 1, 'an Iterable object is one element';
is (It.new,)».a.flat(:hammer).join(','), '8,9', 'whose items are walked';

is @p.join('|'), 'P(1)|P(20)|P(3)', 'join asks the user Str';
is (P.new(a => 1) but role { method Str { 'mixed' } }, @p[0]).join('|'), 'mixed|P(1)', 'join of a mixin';
is ('a'.IO, 'b/c'.IO).join('|'), 'a|b/c', 'join of paths';
is (Date.new('2026-12-27'), 1).join('|'), '2026-12-27|1', 'join of a Date';
class MyPath is IO::Path { method Str { 'mine' } }
is (MyPath.new('a'), 'b'.IO).join('|'), 'mine|b', 'join of a subclass with its own Str';
class Bad { method Str { die 'no text' } }
throws-like { (Bad.new,).join }, X::AdHoc, message => 'no text', 'join passes the exception on';

class NoStr { has $.v = 1 }
like (NoStr.new, NoStr.new).join('|'), /^ 'NoStr<' \d+ '>|NoStr<' \d+ '>' $/, 'join without a Str';
