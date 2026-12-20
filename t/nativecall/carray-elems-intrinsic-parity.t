use Test;
use NativeCall;

# ADR-22471 amendment 2, D7: `.elems` on a `CArray` instance answers
# `nqp::elems(self)` without running the pinned method's frame. The answers
# match raku's, and the same program prints the same thing with the
# intrinsics turned off (MUTSU_NATIVECALL_INTRINSICS=0).

plan 11;

my $empty = CArray[num64].new;
is $empty.elems, 0, 'an empty CArray[num64]';

my $filled = CArray[num64].new(1e0, 2e0, 3e0);
is $filled.elems, 3, 'a filled CArray[num64]';

my $grown = CArray[num64].new;
$grown[$_] = $_.Num for ^5;
is $grown.elems, 5, 'a CArray[num64] grown by stores';
$grown[9] = 1e0;
is $grown.elems, 10, 'a store past the end grows it';

is CArray[Str].new('a', 'b').elems, 2, 'a CArray[Str]';
is CArray[int32].new(1, 2, 3, 4).elems, 4, 'a CArray[int32]';

my @seen = (^3).map({ $filled.elems });
is-deeply @seen, [3, 3, 3], 'repeated calls agree';

class Counting is CArray[int32] {
    method elems() { 42 }
}
is Counting.new.elems, 42, "a subclass's own elems runs";

my $program = q:to/END/;
use NativeCall;
my $c = CArray[num64].new;
my @out;
for ^4 { $c[$_ * 2] = 1e0; @out.push: $c.elems }
@out.push: CArray[Str].new('x').elems;
@out.push: CArray[int32].new(1, 2).elems;
class Counting is CArray[int32] { method elems() { 42 } }
@out.push: Counting.new.elems;
say @out.join(',');
END

my $file = $*TMPDIR.add("carray-elems-intrinsic-parity-$*PID.raku");
$file.spurt($program);
LEAVE { $file.unlink if $file }

sub run-with(%env) {
    my $proc = run $*EXECUTABLE, $file, :out, :err, :env(%*ENV, %env);
    ($proc.exitcode, $proc.out.slurp(:close), $proc.err.slurp(:close))
}

my ($on-code, $on-out, $on-err) = run-with({});
my ($off-code, $off-out, $off-err) = run-with({ MUTSU_NATIVECALL_INTRINSICS => '0' });

is $on-code, 0, 'the program runs with the intrinsic' or diag $on-err;
is $off-code, 0, 'the program runs without it' or diag $off-err;
is $on-out, $off-out, 'both print the same';
