# Built-in methods called on `@!` and `%!` attributes, in methods called often
# enough to run compiled (ADR-22989).
use Test;

plan 56;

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
