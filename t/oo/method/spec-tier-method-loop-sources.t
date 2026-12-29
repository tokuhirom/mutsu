# `for` over `@l.sort`, `%h.values` and `%h.kv` in a compiled method body.
use Test;

plan 27;

class Loops {
    has @.l = 3, 1, 2;
    has %.h = a => 1, b => 2, c => 3;
    has @.seen;
    method sorted-topic()  { my $s = ''; for @!l.sort { $s ~= $_ }; $s }
    method sorted-named()  { my $s = ''; for @!l.sort -> $v { $s ~= $v }; $s }
    method reversed()      { my $s = ''; for @!l.reverse { $s ~= $_ }; $s }
    method values-named()  { my $s = 0; for %!h.values -> $v { $s += $v }; $s }
    method values-topic()  { my $s = 0; for %!h.values { $s += $_ }; $s }
    method list-values()   { my $s = 0; for @!l.values -> $v { $s += $v }; $s }
    method pairs()         { my %r; for %!h.kv -> $k, $v { %r{$k} = $v * 2 }; %r }
    method list-kv()       { my $s = ''; for @!l.kv -> $i, $v { $s ~= "$i$v " }; $s }
    method keys()          { my $n = 0; for %!h.keys { $n += .chars }; $n }
    method skips()         { my $s = 0; for %!h.values -> $v { next if $v == 2; $s += $v }; $s }
    method stops()         { my $s = ''; for @!l.sort -> $v { last if $v > 2; $s ~= $v }; $s }
    method nested()        { my $n = 0; for %!h.kv -> $k, $v { for @!l.sort -> $x { $n += $v * $x } }; $n }
    method returns()       { for %!h.kv -> $k, $v { return $k if $v == 2 }; 'none' }
    # The loop body calls a method, and changes what the loop reads.
    method note-it($x)     { @!seen.push($x); $x }
    method calls()         { my $s = 0; for %!h.values -> $v { $s += self.note-it($v) }; $s }
    method changes-hash()  { my @s; for %!h.values -> $v { @s.push($v); %!h{$_} = 10 for <a b c> }; @s.sort.join(' ') }
    method changes-kv()    { my @s; for %!h.kv -> $k, $v { @s.push($v); %!h{$_} = 10 for <a b c> }; @s.sort.reverse.join(' ').substr(0, 5) }
    method changes-list()  { my @s; for @!l.sort -> $v { @s.push($v); @!l[$_] = 10 for ^3 }; @s.join(' ') }
    method writes()        { for %!h.values { $_ *= 2 }; %!h<a b c>.join(' ') }
    method writes-sorted() { for @!l.sort { $_ += 1 }; @!l.join(' ') }
}

my $o = Loops.new;
sub hot(&f) { my $r; $r = f() for ^300; $r }

is hot({ $o.sorted-topic }), '123', 'for @l.sort { $_ }';
is hot({ $o.sorted-named }), '123', 'for @l.sort -> $v';
is hot({ $o.reversed }), '213', 'for @l.reverse { $_ }';
is hot({ $o.values-named }), 6, 'for %h.values -> $v';
is hot({ $o.values-topic }), 6, 'for %h.values { $_ }';
is hot({ $o.list-values }), 6, 'for @l.values -> $v';
is-deeply hot({ $o.pairs }), { a => 2, b => 4, c => 6 }, 'for %h.kv -> $k, $v';
is hot({ $o.list-kv }), '03 11 22 ', 'for @l.kv -> $i, $v';
is hot({ $o.keys }), 3, 'for %h.keys { .chars }';
is hot({ $o.skips }), 4, 'next';
is hot({ $o.stops }), '12', 'last';
is hot({ $o.nested }), 36, 'one in the other';
is hot({ $o.returns }), 'b', 'return out of the loop';
is hot({ $o.calls }), 6, 'a method call in the loop';
is $o.seen.elems, 900, '... made once an iteration';

# Each has a fresh object: these change it.
sub fresh($name) { my $r; $r = Loops.new."$name"() for ^300; $r }
like fresh('changes-hash'), /^ \d ' 10 10' $/, 'a value stored while the loop runs is read';
is fresh('changes-kv'), '10 10', '... with .kv too';
is fresh('changes-list'), '1 10 10', '... and in a sorted list';
is fresh('writes'), '2 4 6', 'a write through $_ of %h.values';
is fresh('writes-sorted'), '4 2 3', 'a write through $_ of @l.sort';

# Other contents.
is Loops.new(l => []).sorted-named, '', 'an empty list';
is Loops.new(h => {}).values-named, 0, 'an empty hash';
is-deeply Loops.new(h => {}).pairs, {}, '... with .kv';
my $words = Loops.new(l => <pear fig apple>);
is hot({ $words.sorted-named }), 'applefigpear', 'words';
my $rats = Loops.new(l => [1.5, 0.5, 2], h => { x => 0.25, y => 1e0 });
is hot({ $rats.sorted-named }), '0.51.52', 'Rats with an Int';
is hot({ $rats.values-named }), 1.25, 'a Rat with a Num';

# A Map has no containers to hand out.
my $map = class { has $.m; method go() { my $s = ''; for $!m.kv -> $k, $v { $s ~= "$k$v" }; $s } }.new(m => Map.new((a => 1)));
is hot({ $map.go }), 'a1', 'a Map';
