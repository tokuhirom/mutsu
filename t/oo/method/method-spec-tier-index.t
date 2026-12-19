use Test;

# Compiled bodies of the specializing tier (ADR-22739 S3) that read array
# elements of an `@` parameter and call a private code attribute
# (`&!f($x)`). Each method runs past the settle point (called in sink
# position, as the tier is entered there); the results must be those of its
# frame.

plan 6;

my constant N = 1500;

class Region {
    has &.integrand;
    has $.lo;
    has $.hi;
    has $.sum = 0;
    method eval(@point) {
        my $x = $!lo + ($!hi - $!lo) * @point[0];
        $!sum = $!sum + ($!hi - $!lo) * &!integrand($x);
    }
    method second(@pair) { $!sum = $!sum + @pair[1] }
    method past-end(@pair) { $!sum = $!sum + (@pair[5] // 100) }
}

my $r = Region.new(integrand => -> $x { $x * 2 }, lo => 0, hi => 10);
my @p = 0.5,;
$r.eval(@p) for ^N;
is $r.sum, N * 100, 'an element of an @ parameter and a code attribute call';

my $s = Region.new(lo => 0, hi => 1);
$s.second(($_, $_ + 1)) for ^N;
is $s.sum, (^N).sum + N, 'a List argument bound to an @ parameter';

my $t = Region.new(lo => 0, hi => 1);
$t.past-end([1, 2]) for ^N;
is $t.sum, N * 100, 'an index past the end reads as undefined';

# A closure with an `is rw` parameter writes back into the body's `my`.
class Bumper {
    has &.f;
    has $.last;
    method run() { my $x = 1; &!f($x); $!last = $x }
}
my $b = Bumper.new(f => -> $v is rw { $v = $v + 4 });
$b.run for ^N;
is $b.last, 5, 'an rw argument of a code attribute call';

# A typed array is bound by the frame.
class Typed {
    has $.sum = 0;
    method first(@a) { $!sum = $!sum + @a[0] }
}
my Int @typed = 3, 4;
my $ty = Typed.new;
$ty.first(@typed) for ^N;
is $ty.sum, N * 3, 'a typed array argument';

# The integrand changes between calls through a fresh object.
my $total = 0;
for ^N -> $i {
    my $q = Region.new(integrand => -> $x { $x + $i }, lo => 0, hi => 1);
    $q.eval(@p);
    $total += $q.sum;
}
is $total, N * 0.5 + (^N).sum, 'each object calls its own integrand';
