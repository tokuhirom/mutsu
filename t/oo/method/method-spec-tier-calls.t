use Test;

# Compiled bodies of the specializing tier that call methods (ADR-22739 S3).
# A body runs without a frame until an op it cannot run comes after a call;
# a frame then continues the body from that op. Each method is called past
# the settle point, then made to stop part-way; the results must be those of
# the method's frame.

plan 13;

my constant N = 1500;

class Box {
    has $.r = 0;
    method bump($d) { $!r = $!r + $d; self }
    method half($d) { $d / 2 }
    method val($d) { $d == 5000 ?? ~$d !! $d }
}

class User {
    has $.box = Box.new;
    has $.count is rw = 0;
    method !inc($d) { $!count = $!count + $d; $d }
    method go($a) {
        my $x = self!inc($a);
        my $b = $!box;
        $b.bump($x);
        $!count
    }
    method twice($a) {
        my $b = $!box;
        my $h = $b.val($a);
        $h * 2
    }
    method late($a) {
        my $b = $!box;
        $b.bump(1);
        $!count = $!count + 1;
        $a + 1
    }
}

my $u = User.new;
$u.go($_) for ^N;
is $u.count, [+](^N), 'a private call and a call on a local, in a compiled body';
is $u.box.r, [+](^N), 'the callee stored on its own object';

my $sum = 0;
$sum += $u.twice($_) for ^N;
is $sum, 2 * [+](^N), 'a call result used in arithmetic';
is $u.twice(5000), 10000, 'a Str result: the frame continues after the call';
is $u.twice(2.5), 5, 'a Rat result: the frame continues after the call';

my $v = User.new;
$v.late($_) for ^N;
is $v.count, N, 'stores after a call are made at once';
is $v.box.r, N, 'the call ran once per call';
$v.count = '10';
is $v.late(7), 8, 'a stop after the call does not repeat it';
is $v.box.r, N + 1, 'the callee ran exactly once for that call';
is $v.count, 11, 'and the frame made the store after it';

class Dier {
    method boom($x) { die "boom $x" if $x == 99; $x }
}
class Caller {
    has $.d = Dier.new;
    method run($x) { my $d = $!d; my $r = $d.boom($x); $r + 1 }
}
my $c = Caller.new;
my $acc = 0;
$acc += $c.run($_) for 100 ..^ 100 + N;
is $acc, [+](101 .. 100 + N), 'a calling body whose callee does not die';
throws-like { $c.run(99) }, X::AdHoc, message => 'boom 99',
    'a callee that dies under a compiled body';
my $bt = (try { $c.run(99) }) // $!.backtrace.Str;
like $bt, /'method run'/, 'the backtrace names the calling method';
