use Test;

# `for %h.keys -> $k { ... }` in compiled bodies of the specializing tier
# (ADR-22739). Each method runs past the settle point (called in sink
# position, as the tier is entered there); the results must be those of its
# frame, also when a frame continues the loop in the middle of an iteration
# (MUTSU_SPEC_STRESS=1 stops every run at its first op after an effect).

plan 9;

my constant N = 1500;

class Box {
    has %.kids;
    has $.total = 0;
    has $.joined = '';
    has &.f;
    method count() {
        my $n = 0;
        for %!kids.keys -> $k {
            $n = $n + %!kids{$k};
        }
        $!total = $!total + $n;
    }
    method spell() {
        my $s = '';
        for %!kids.keys.sort -> $k { $s = $s ~ $k }
        $!joined = $s;
    }
    method each() {
        for %!kids.keys -> $k {
            $!total = $!total + &!f($k);
        }
        self
    }
    method common($other) {
        my $n = 0;
        for %!kids.keys -> $k {
            if $other.kids{$k}:!exists {
                $n = $n + 100;
            } else {
                $n = $n + 1;
            }
        }
        $!total = $!total + $n;
    }
    method from($other) {
        for $other.kids.keys -> $k {
            $!total = $!total + 1;
        }
        self
    }
}

class Held {
    has $.kids;
}

my $a = Box.new(kids => { a => 1, b => 2, c => 3 });
$a.count for ^N;
is $a.total, N * 6, 'a loop over keys reads the hash';

$a.spell for ^N;
is $a.joined, 'abc', 'a sorted key list runs as the frame does';

my $b = Box.new(kids => { x => 1, yy => 2 }, f => -> $k { $k.chars });
$b.each for ^N;
is $b.total, N * 3, 'a loop over keys calls a code attribute';

my $c = Box.new(kids => { p => 1, q => 2, r => 3 }, f => -> $k { next if $k eq 'q'; 10 });
$c.each for ^N;
is $c.total, N * 20, 'a next raised in a call goes to the loop';

my $d = Box.new;
$d.count for ^N;
is $d.total, 0, 'an empty hash runs no iteration';

my $e = Box.new;
$e.from($a) for ^N;
is $e.total, N * 3, "a loop over another object's keys";

role Odd { method keys() { <only> } }
my $f = Box.new;
my $g = Held.new(kids => { m => 1, n => 2 } but Odd);
$f.from($g) for ^N;
is $f.total, N * 1, "a role's keys answers for the hash";

my $h = Box.new(kids => { a => 1, b => 2, z => 3 });
$h.common($a) for ^N;
is $h.total, N * 102, ':exists and :!exists of another hash';

my $i = Box.new(kids => { a => 1 });
$i.common(Box.new(kids => { a => Nil })) for ^N;
is $i.total, N * 1, 'a key whose value is Nil exists';
