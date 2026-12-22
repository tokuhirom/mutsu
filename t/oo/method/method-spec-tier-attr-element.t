use Test;

# `@!a[$i]` in a hot method: the element is read out of the attribute's own
# array (ADR-22989 N3). Every read must see the array as it is at that point,
# and every shape the short read declines must keep its answer.

plan 15;

class Leaf { has $.v }

class C {
    has @.a;
    has @.b;
    has $.item;
    has $.x = 2;
    method one { 1 }
    method me { self }
    method at($i) { self.one; my $k = $i; @!a[$k] }
    method first { self.one; @!a[0] }
    method second { self.one; @!a[1] }
    method sum { my $s = 0; for ^@!a.elems -> $i { $s += @!a[$i] * @!b[$i]; self.one }; $s }
    method after-push($v) { self.one; my $n = @!a.elems; @!a.push($v); @!a[$n] }
    method after-clear { self.one; my $v = @!a[0]; @!a = []; self.one; ($v, @!a[0]) }
    method replace(@new) { @!a = @new; self }
    method swapped(@new) { self.one; my $v = @!a[0]; self.replace(@new); my $w = @!a[0]; "$v $w" }
    method both { self.one; my $o = self; $o.me === self }
    method through { self.one; my $l = @!a[0]; my $m = $l; self.one; $m.v }
    method stored($n) { self.one; $!x = $n; my $y = $!x; $y + $!x }
}

my $c = C.new(a => [1, 2, 3], b => [10, 20, 30]);
my $t = 0;
$t += $c.at($_ % 3) for ^900;
is $t, 1800, 'a variable index';
$t = 0;
$t += $c.first + $c.second for ^600;
is $t, 1800, 'constant indexes';
$t = 0;
$t += $c.sum for ^400;
is $t, 400 * 140, 'two arrays in a loop';

is-deeply $c.at(7), Any, 'past the end';
throws-like { $c.at(-1) }, Exception, 'a negative index';
is $c.at(1.9), 2, 'a Rat index truncates';
is $c.at('2'), 3, 'a Str index';

my $p = C.new(a => [5]);
my $last;
$last = $p.after-push($_) for ^500;
is $last, 499, 'an element pushed in the same call';

my @got = (^400).map: { C.new(a => [$_, 1]).after-clear };
is-deeply @got[399].List, (399, Any), 'an array emptied in the same call';

my $r = C.new(a => ['old']);
my $s;
for ^400 { $r.replace(['old']); $s = $r.swapped(['new']) }
is $s, 'old new', 'an array replaced by a callee';

is $c.both, True, 'the receiver is itself';
$c.both for ^400;
is $c.both, True, 'and still once hot';

my $o = C.new(a => [Leaf.new(v => 7)]);
$t = 0;
$t += $o.through for ^500;
is $t, 3500, 'an object element held in variables';

my Int @typed = 4, 5;
my $q = C.new(a => @typed, b => [1, 1]);
$t = 0;
$t += $q.sum for ^400;
is $t, 3600, 'elements given from a typed array';

$t = 0;
$t += $c.stored($_) for ^500;
is $t, 2 * (^500).sum, 'an attribute read after its store';
