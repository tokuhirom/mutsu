# `@x = e` on a routine's own `my @x`, `()`, `[@x]` / `$[ @x ]`, typed `@`
# attributes and `@objs».method` in the specializing tier (ADR-22989): every
# answer must be the one the plain interpreter gives, hot or cold.
use Test;

plan 32;

my constant N = 400;
sub hot(&code) {
    my $last;
    $last = code($_) for ^N;
    $last
}

class Refill {
    has @.a;
    has Str @.s;
    has Int @.n;
    has @.kept;
    method plain($i)   { my @c = 1, 2, 3; @c = $i, $i + 1; @c.elems ~ ':' ~ @c.join(',') }
    method attr($i)    { my @c = 9; @c = @!a; @c.push($i); @c.join(',') ~ '|' ~ @!a.join(',') }
    method selfish($i) { my @c = $i, 2, 3; @c = @c; @c = @c[1], @c[0]; @c.join(',') }
    method empty($i)   { my @c = $i, 2; @c = (); @c.push(5); @c.join(',') }
    method seq($i)     { my @c = 1; @c = (1, 2, $i).map(* + 1); @c.join(',') }
    method kv-seq($i)  { my @c; @c = self.doubled($i); @c.elems ~ ':' ~ @c.join(',') }
    method doubled($i) { ($i, 4).map(* * 2) }
    method shared($i)  { my @c = 1, 2; my @o := @c; @c = $i, 8; @o.join(',') }
    method boxed($i)   { my @c = $i, 2; my $k = $[ @c ]; @c = 7, 7; $k.elems ~ ':' ~ $k.join(',') }
    method nested($i)  { my @c = 1, 2; my $l = $(@c.List); [$l].elems ~ ',' ~ [@c].elems ~ ',' ~ [@c.List].elems }
    method expr($i)    { my @c; if $i >= 0 and @c = @!a { return 'full ' ~ @c.elems }; 'none' }
    method none($i)    { my @c = 1, 2; my $r = 'x'; $r = 'taken' if @c = (); $r ~ @c.elems }
    method closed($i)  { my @c = 1, 2; my &f = { @c.join('-') }; @c = $i, 3; f() }
    method keep($i)    { my @c = $i, 1; @!kept = @c; @c = 5, 6; @!kept.join(',') }
    method scalar($i)  { my @c = 1; @c = $[4, 5]; @c.elems }
    method nil($i)     { my @c = 1, 2; @c = Nil; @c.elems ~ @c[0].raku }
    method typed($i)   { @!s = "a$i", 'b'; my @c = @!s; @c.push(3); @c.elems ~ ':' ~ @c.of.^name ~ ':' ~ @!s.of.^name }
    method typed-n($i) { @!n = $i, 2; @!n = (); @!n.push(4); @!n.of.^name ~ @!n.join(',') }
    method loop($i)    { my @c = 1, 2, $i; my $s = ''; for @c { $s ~= $_; @c = (7, 8) if $_ == 1 }; $s ~ '|' ~ @c.join(',') }
    method kv-loop($i) { my @c = 1, 2, $i; my $s = ''; for @c.kv -> $k, $v { $s ~= "$k$v "; @c = (7, 8) if $k == 0 }; $s }
    method in-loop($i) { my @c = 1, 2, $i; my $s = ''; for ^3 { my @d = @c; @c = @d[1..*]; $s ~= @c.elems }; $s }
    method after($i)   { my @c = 1, 2, $i; my $s = 0; for @c { $s += $_ }; @c = $s, 1; @c.join(',') }
    method slice($i)   { my @c = <a b c>; @!s = @c[1..*]; @!s.join(',') }
    method bad($v)     { @!s = 'fine', $v; @!s.join(',') }
}

my $o = Refill.new(a => (1, 2), s => <p q>, n => (1,));
is hot({ $o.plain($_) }), '2:399,400', 'a refilled array holds the new contents only';
is hot({ $o.attr($_) }), '1,2,399|1,2', 'filled from an attribute, it is a copy';
is hot({ $o.selfish($_) }), '2,399', 'filled from itself';
is hot({ $o.empty($_) }), '5', 'emptied by ()';
is hot({ $o.seq($_) }), '2,3,400', 'filled from a Seq';
is hot({ $o.kv-seq($_) }), '2:798,8', 'filled from a method that returns a Seq';
is hot({ $o.shared($_) }), '399,8', 'a bound name sees the refill';
is hot({ $o.boxed($_) }), '2:399,2', '$[ @c ] copies the elements';
is hot({ $o.nested($_) }), '1,2,2', '[ ] flattens an array, not an itemized list';
is hot({ $o.expr($_) }), 'full 2', 'the assignment as a condition';
is hot({ $o.none($_) }), 'x0', 'an empty assignment is false';
is hot({ $o.closed($_) }), '399-3', 'a closure sees the refill';
is hot({ $o.keep($_) }), '399,1', 'an attribute filled from it keeps its own';
is hot({ $o.scalar($_) }), 1, 'an itemized array is one element';
is hot({ $o.nil($_) }), '1Any', 'Nil is one undefined element';
is hot({ $o.typed($_) }), '3:Mu:Str', 'the element type stays with the attribute';
is hot({ $o.typed-n($_) }), 'Int4', 'a typed attribute stays typed when emptied';
is hot({ $o.slice($_) }), 'b,c', 'a typed attribute from a slice';
is hot({ $o.loop($_) }), '12399|7,8', 'a loop over the array keeps its elements';
is hot({ $o.kv-loop($_) }), '01 12 2399 ', 'so does one over its .kv';
is hot({ $o.in-loop($_) }), '210', 'refilled inside a loop over something else';
is hot({ $o.after($_) }), '402,1', 'refilled after a loop over it';
is hot({ $o.bad("v$_") }), 'fine,v399', 'a typed attribute takes its type';
dies-ok { $o.bad(3) }, 'and refuses another';
is $o.bad('again'), 'fine,again', 'and works after the refusal';

class Sub is Str { }
is $o.bad(Sub.new(value => 'k')).chars, 6, 'an object of a subclass is taken';
nok $o.s[5].defined, 'reading past the end is undefined';

class Field {
    has $.t;
    method Str { $!t.defined ?? "<$!t>" !! 'undef' }
    method bump { $!t++; self }
}
class Row {
    has @.f;
    method strs   { @!f».Str }
    method joined { @!f».Str.join(' ') }
}
my $row = Row.new(f => (Field.new(t => 1), Field.new(t => 'b'), Field.new));
is hot({ $row.joined }), '<1> <b> undef', '».Str calls the objects\' own Str';
is $row.strs.elems, 3, 'one result an element';
is hot({ Row.new(f => (Field.new(t => $_), 7, 'x')).joined }), '<399> 7 x', 'objects and plain values together';
is hot({ Row.new(f => ()).joined }), '', 'no element';
class Field2 is Field { method Str { 'two' } }
$row.f.push(Field2.new);
is $row.joined, '<1> <b> undef two', 'a subclass answers for itself';
