# `for @a { ...self.m($_)... }` in methods run often enough to be compiled
# (ADR-22989): `$_` is the element's container. The file prints its own TAP:
# Test reads its callers' variables by name, and a program that does keeps such
# a loop on the frame.

my $n = 0;
sub is($got, $want, $name) {
    my $ok = $got eq $want;
    say ($ok ?? 'ok ' !! 'not ok '), ++$n, " - $name";
    say "# got $got, expected $want" unless $ok;
}
sub twice($x) { $x * 2 }

say "1..17";

class Topic {
    has @!l = 1, 2, 3;
    has $!n = 0;
    method one($x) { $x + 1 }
    method up($x is rw) { $x++ }
    method raw(\x) { x = 9 }
    method put($i, $v) { @!l[$i] = $v; 0 }
    method sum(@a) { my $s = 0; for @a { $s += self.one($_) }; $s }
    method bump(@a) { for @a { self.up($_) }; @a.join(',') }
    method both(@a) { my $s = 0; for @a { $s += self.one($_); self.up($_); $s += $_ }; $s }
    method nine(@a) { for @a { self.raw($_) }; @a.join(',') }
    method own() { my $s = 0; for @!l { self.put(0, 50); $s += self.one($_) }; $s }
    method late() { my @r; for @!l { self.put(1, 70); @r.push(self.one($_)) }; @!l[1] = 2; @r.join(',') }
    method grow(@a) { my $n = 0; for @a { @a.push(self.one($_)) if @a < 6; $n++ }; $n }
    method cut(@a) { my $s = ''; for @a { next if self.one($_) == 3; last if $_ == 4; $s ~= $_ }; $s }
    method nested(@a) { my $s = 0; for @a { for @$_ { $s += self.one($_) } }; $s }
    method undef(@a) { my $n = 0; for @a { $n++ if self.def($_) }; $n }
    method bufs($b) { my $s = 0; for @$b { $s += self.one($_) }; $s }
    method sub-call(@a) { my $s = 0; for @a { $s += twice($_) }; $s }
    method shift-in(@a) { my @r; for @a { my $was = $_; self.turn(@a); @r.push("$was,$_"); last if @r == 2 }; @r.join(' ') }
    method turn(@a) { @a.push(@a.shift) }
    method def($x) { $x.defined }
}

my $t = Topic.new;
my $last;
my @a = 1, 2, 3;
$last = $t.sum(@a) for ^400;
is $last, 9, 'a call on each $_';
$last = $t.sum((1, 2, 3)) for ^400;
is $last, 9, 'over a List';
$last = $t.bump(@a) for ^400;
is $last, '401,402,403', 'an `is rw` parameter takes the element';
@a = 1, 2, 3;
$last = $t.both(@a) for ^400;
is @a.join(','), '401,402,403', 'and writes through it in the middle of an iteration';
is $last, 1206 + 1206, 'and $_ reads what was written';
is $t.nine(@a), '9,9,9', 'a raw parameter too';
$last = $t.own for ^400;
is $last, 51 + 3 + 4, '$_ is the element: a store made by a call is seen';
$last = $t.late for ^400;
is $last, '51,71,4', 'also one into a later element';
$last = do { my @g = 1, 2, 3; $t.grow(@g) } for ^400;
is $last, 6, 'an array that grows while it is read';
$last = $t.cut([1, 2, 3, 4, 5]) for ^400;
is $last, '13', 'next and last';
$last = $t.nested([[1, 2], [3]]) for ^400;
is $last, 9, 'a loop inside another';
$last = $t.undef([1, Any, 3, Int]) for ^400;
is $last, 2, 'elements that are type objects';
is (try { $t.bump((1, 2)); 1 }) // $!.^name, 'X::Parameter::RW', 'a List has no containers to write to';
$last = $t.bufs(Buf.new(1, 2)) for ^400;
is $last, 5, 'over a Buf';
$last = $t.sub-call(@a = 1, 2, 3) for ^400;
is $last, 12, 'a sub called on each $_';
my @c = 1, 2, 3;
$last = $t.shift-in(@c) for ^400;
is @c.elems, 3, 'an array shifted and pushed while it is read';
is $last, '1,1 3,3', '$_ stays the element that was bound';
