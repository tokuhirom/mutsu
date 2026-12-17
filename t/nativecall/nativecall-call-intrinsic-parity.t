use Test;
use NativeCall;

# ADR-22471 D1: a call of an `is native` routine runs the pinned NativeCall's
# replacement closure as a VM intrinsic on its common path. The same program
# must print the same thing with the intrinsic turned off
# (MUTSU_NATIVECALL_INTRINSICS=0), whatever path each call takes: plain calls,
# a Str argument, a pointer return, an arity error, a callback, a definite
# return constraint, a wrapped and then unwrapped routine, a role mixed in
# after the first call, and calls from several threads.

plan 3;

my $program = q:to/END/;
use NativeCall;
sub labs(long --> long) is native {*}
sub strlen(Str --> size_t) is native {*}
sub getenv(Str --> Str) is native {*}
sub malloc(size_t --> Pointer) is native {*}
sub free(Pointer) is native {*}
sub malloc-d(size_t --> Pointer:D) is native is symbol('malloc') {*}
sub qsort(CArray[int32], size_t, size_t, &cmp (Pointer[int32], Pointer[int32] --> int32)) is native {*}

my $sum = 0;
$sum += labs(-$_) for ^200;
say "sum $sum";
say "strlen {strlen('hello')} {strlen('')}";
say "getenv {getenv('MUTSU_PARITY_NOPE').defined}";
my $p = malloc(16);
say "pointer {$p.defined} {$p.^name}";
free($p);
say "arity: ", (try { labs(1, 2); 'none' }) // $!.^name;
say "named: ", (try { labs(:x(1)); 'none' }) // $!.^name;
my $pd = malloc-d(8);
say "checked {$pd.defined}";
free($pd);
my $a = CArray[int32].new(3, 1, 2);
qsort($a, 3, 4, -> $x, $y { $x.deref <=> $y.deref });
say "sorted {$a[0]} {$a[1]} {$a[2]}";
my $h = &labs.wrap(-> |c { callsame() + 1000 });
say "wrapped {labs(-5)}";
&labs.unwrap($h);
say "unwrapped {labs(-5)}";
role Tagged { method tag { 'tagged' } }
&strlen does Tagged;
say "after does {strlen('abc')} {&strlen.tag}";
my @r = await (^4).map: -> $t { start { my $s = 0; $s += labs(-$_) for ^100; $s } };
say "threads {@r}";
END

my $file = $*TMPDIR.add("nativecall-intrinsic-parity-$*PID.raku");
$file.spurt($program);
LEAVE $file.unlink;

sub run-with(%env) {
    my $proc = run $*EXECUTABLE, $file, :out, :err, :env(%*ENV, %env);
    ($proc.exitcode, $proc.out.slurp(:close), $proc.err.slurp(:close))
}

my ($on-code, $on-out, $on-err) = run-with({});
my ($off-code, $off-out, $off-err) = run-with({ MUTSU_NATIVECALL_INTRINSICS => '0' });

is $on-code, 0, 'the program runs with the intrinsic' or diag $on-err;
is $off-code, 0, 'the program runs without it' or diag $off-err;
is $on-out, $off-out, 'both print the same';
