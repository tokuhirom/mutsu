# Built-in methods called on `@!` and `%!` attributes, in methods called often
# enough to run compiled (ADR-22989).
use Test;

plan 72;

class Bag-of {
    has @!l;
    has %!h;
    has Int @!t;
    has @.p;
    submethod TWEAK { @!l = 3, 1, 2; %!h = a => 1, b => 2; @!t = 5, 6 }
    method set-list(*@v) { @!l = @v; self }
    method reset-hash() { %!h = a => 1, b => 2; self }
    method list() { @!l.raku }
    method hash() { %!h.sort.raku }

    method join-with()   { @!l.join(',') }
    method join-param($s) { @!l.join($s) }
    method join-typed()  { @!t.join('-') }
    method join-public() { @!p.join('+') }
    method head-of($n)   { @!l.head($n).raku }
    method tail-of($n)   { @!l.tail($n).raku }
    method first-one()   { @!l.head }
    method last-one()    { @!l.tail }
    method sorted()      { @!l.sort.join(' ') }
    method reversed()    { @!l.reverse.join(' ') }
    method distinct()    { @!l.unique.raku }
    method as-list()     { @!l.List.raku }
    method gisted()      { @!l.gist }
    method stringy()     { ~@!l }
    method biggest()     { @!l.max }
    method rotated($n)   { @!l.rotate($n).raku }
    method hash-keys()   { %!h.keys.sort.join(',') }
    method hash-values() { %!h.values.sort.join(',') }
    method hash-kv()     { %!h.kv.elems }
    method hash-pairs()  { %!h.pairs.sort.raku }
    method hash-count()  { %!h.elems }
    method hash-gist()   { %!h.gist }
    method chained()     { @!l.join(',').chars + %!h.keys.elems }

    method pushed($x)    { @!l.push($x); @!l.elems }
    method popped()      { @!l.pop }
    method shifted()     { @!l.shift }
    method unshifted($x) { @!l.unshift($x); @!l[0] }
    method appended()    { @!l.append(7, 8); @!l.join(',') }
    method spliced()     { @!l.splice(1, 1).raku }
    method bump-all()    { $_++ for @!l.values; @!l.join(',') }
    method bump-rev()    { for @!l.reverse { $_ *= 2 }; @!l.join(',') }
    method bump-hash()   { $_++ for %!h.values; %!h<a> }
    method alias-pair()  { my $p = @!l.pairs[0]; $p.value = 9; @!l.join(',') }
    method kept-list()   { my $s = @!l.List; @!l.push(4); ($s.elems, @!l.elems).raku }
    method kept-head()   { my $s = @!l.head(2); @!l[0] = 8; $s.raku }
    method sorted-in()   { @!l = @!l.sort; @!l.join(',') }
    method doubled()     { @!l = |@!l.reverse, |@!l; @!l.join(',') }
    method seen-later($x) { my $before = @!l.join(','); @!l.push($x); $before ~ '|' ~ @!l.join(',') }
}

sub often(&call) { my $r; $r = call() for ^40; $r }

my $b = Bag-of.new(p => (1, 2));
is often({ $b.join-with }), '3,1,2', '.join(SEP)';
is often({ $b.join-param(';') }), '3;1;2', '.join($sep)';
is often({ $b.join-param(0) }), '30102', '.join of a number';
is often({ $b.join-typed }), '5-6', 'on a typed attribute';
is often({ $b.join-public }), '1+2', 'on a public one';
is often({ $b.head-of(2) }), '(3, 1).Seq', '.head(n)';
is often({ $b.head-of(0) }), '().Seq', '.head(0)';
is often({ $b.head-of(* - 1) }), '(3, 1).Seq', '.head(* - 1)';
is often({ $b.tail-of(2) }), '(1, 2).Seq', '.tail(n)';
is often({ $b.first-one }), 3, '.head';
is often({ $b.last-one }), 2, '.tail';
is often({ $b.sorted }), '1 2 3', '.sort';
is often({ $b.reversed }), '2 1 3', '.reverse';
is often({ $b.distinct }), '(3, 1, 2).Seq', '.unique';
is often({ $b.as-list }), '(3, 1, 2)', '.List';
is often({ $b.gisted }), '[3 1 2]', '.gist';
is often({ $b.stringy }), '3 1 2', 'as a string';
is often({ $b.biggest }), 3, '.max';
is often({ $b.rotated(1) }), '(1, 2, 3).Seq', '.rotate(n)';
is often({ $b.hash-keys }), 'a,b', '.keys';
is often({ $b.hash-values }), '1,2', '.values';
is often({ $b.hash-kv }), 4, '.kv';
is often({ $b.hash-pairs }), '(:a(1), :b(2)).Seq', '.pairs';
is often({ $b.hash-count }), 2, '.elems of a hash';
is often({ $b.hash-gist }), '{a => 1, b => 2}', '.gist of a hash';
is often({ $b.chained }), 7, 'two in one body';
is $b.list, '[3, 1, 2]', 'the list is as it was';
is $b.hash, '(:a(1), :b(2)).Seq', 'and so is the hash';

# Methods that write the attribute.
is often({ $b.set-list(3, 1, 2).pushed(5) }), 4, '.push';
is $b.list, '[3, 1, 2, 5]', 'is kept';
is often({ $b.set-list(3, 1, 2).popped }), 2, '.pop';
is $b.list, '[3, 1]', 'is kept';
is often({ $b.set-list(3, 1, 2).shifted }), 3, '.shift';
is $b.list, '[1, 2]', 'is kept';
is often({ $b.set-list(3, 1, 2).unshifted(0) }), 0, '.unshift';
is $b.list, '[0, 3, 1, 2]', 'is kept';
is often({ $b.set-list(3, 1, 2).appended }), '3,1,2,7,8', '.append';
is often({ $b.set-list(3, 1, 2).spliced }), '[1]', '.splice';
is $b.list, '[3, 2]', 'is kept';

# Methods that hand out the elements themselves.
is often({ $b.set-list(3, 1, 2).bump-all }), '4,2,3', 'a loop over .values writes the elements';
is often({ $b.set-list(3, 1, 2).bump-rev }), '6,2,4', 'and so does one over .reverse';
is often({ $b.reset-hash.bump-hash }), 2, 'and over the values of a hash';
is often({ $b.set-list(3, 1, 2).alias-pair }), '9,1,2', '.pairs too';
is often({ $b.set-list(3, 1, 2).kept-list }), '(3, 4)', '.List is a list of its own';
is often({ $b.set-list(3, 1, 2).kept-head }), $b.set-list(3, 1, 2).kept-head, '.head(n) kept past a store';
is often({ $b.set-list(3, 1, 2).sorted-in }), '1,2,3', '.sort stored into the same attribute';
is often({ $b.set-list(3, 1, 2).doubled }), '2,1,3,3,1,2', '.reverse spread into it';
is often({ $b.set-list(3, 1, 2).seen-later(6) }), '3,1,2|3,1,2,6', 'a call after a push sees it';

# What else may answer the call.
class Loud { has $.n; method Str { "<$!n>" } }
is often({ $b.set-list(Loud.new(n => 1), Loud.new(n => 2)).join-with }), '<1>,<2>', 'elements with a Str of their own';
is often({ $b.set-list($(1, 2), 3).join-with }), '1 2,3', 'a nested list';
is often({ $b.set-list().join-with }), '', 'an empty list';
is often({ $b.set-list().first-one }).defined, False, '.head of an empty list';
throws-like { $b.set-list(1).head-of('x') }, Exception, 'a count that is no number';
$b.set-list(3, 1, 2);
is $b.join-param(any(',', ';')).^name, 'Junction', 'a Junction argument';
is $b.join-with, '3,1,2', 'then a plain one';

role Shouting { method join(|) { 'LOUD' } }
class Mixed { has @!m; submethod TWEAK { @!m = 1, 2; @!m does Shouting }; method text() { @!m.join(',') } }
my $m = Mixed.new;
is often({ $m.text }), 'LOUD', 'an attribute with a role mixed in';

# A stack and a queue.
class Stack {
    has @!s;
    has Int @!t = 1, 2, 3;
    has $.n = 0;
    method push($x)   { @!s.push($x); self }
    method pop()      { @!s.pop }
    method shift()    { @!s.shift }
    method swap()     { my $a = @!s.pop; my $b = @!s.pop; @!s.push($a); @!s.push($b); @!s.join(',') }
    method counted()  { $!n++; my $x = @!s.pop; $!n++; $x }
    method dropped()  { @!s.pop; @!s.elems }
    method typed()    { my $x = @!t.pop; @!t.push($x + 1); @!t.of.^name ~ $x }
    method aliased()  { my $l := @!s; my $x = @!s.pop; ($l.elems, $x).join('/') }
    method all()      { @!s.join(',') }
    method in-loop()  { my $t = 0; while @!s { $t += @!s.pop }; $t }
}
my $s = Stack.new;
$s.push($_) for 1..200;
is ($s.pop for ^40).join(','), (161..200).reverse.join(','), '.pop takes the last one';
is ($s.shift for ^40).join(','), (1..40).join(','), '.shift the first';
is $s.all, (41..160).join(','), 'and the rest stays';
is ($s.swap for ^40)[39], $s.all, 'two of each in one method';
is $s.all, (41..160).join(','), 'an even number of swaps changes nothing';
is ($s.counted for ^40).sum, (121..160).sum, 'between two stores';
is $s.n, 80, 'which are both made';
is ($s.dropped for ^40)[39], 40, 'a value nobody reads';
is ($s.typed for ^40)[39], 'Int42', 'a typed attribute';
is ($s.aliased for ^30)[29], '10/51', 'a variable bound to it sees it';
is $s.in-loop, (41..50).sum, 'in a loop';
ok $s.pop ~~ Failure, 'an empty one answers a Failure';
ok $s.shift ~~ Failure, 'also for .shift';
$s.push((1, 2)).push({ a => 1 });
is $s.pop<a>, 1, 'a hash';
is $s.pop, (1, 2), 'a list';
is $s.push(5).pop, 5, 'and a number again';
