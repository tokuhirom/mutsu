# A program-scope routine called through its code object (`my &w = &work;
# w()`) calls its program-scope siblings by name, exactly as a direct call
# does (#19928). Reading `&work` used to bind every sibling it names into a
# capture of the program's activation, so each of its `inc(...)` calls took
# the code-variable path, ~270x slower than a direct call. A block-declared
# sibling still binds per activation (#13037).
use Test;

plan 8;

sub inc($x) { $x + 1 }
sub twice($x) { inc(inc($x)) }
sub work($n) { my $s = 0; for ^$n { $s = inc($s) }; $s }

my &w = &work;
is w(5), 5, 'a code-object call reaches the sibling';
is (&twice)(1), 3, 'a code-object call through two sibling calls';
is (&work, &twice).map({ $_(3) }).join(' '), '3 5', 'code objects in a list';
is (await start { w(4) }), 4, 'a code-object call on a worker thread';

# A wrapper on the sibling is seen through the code-object call too.
my $h = &inc.wrap(-> $x { callsame() * 10 });
is w(2), 110, 'a wrapped sibling is called through its wrapper';
$h.restore;
is w(2), 2, 'and no longer once the wrapper is removed';

# A block-declared sibling still binds the activation that declared it.
my @c;
for 1, 2 -> $v {
    sub a1 { "a$v" ~ b1() }
    sub b1 { "b$v" }
    @c.push(&a1);
}
is @c.map({ $_() }).join(' '), 'a1b1 a2b2', 'block-declared siblings keep their activation';

# Not vacuous: on mutsu, the loop of a routine called through its code
# object runs as a loop kernel calling the sibling's sub kernel.
if $*VM.name eq 'mutsu' {
    my $fixture = $?FILE.IO.parent(2).add('fixtures/routine-code-object-call-sibling.raku').Str;
    my %env = %*ENV;
    %env<MUTSU_VM_STATS> = '1';
    my $proc = run($*EXECUTABLE, $fixture, :out, :err, :%env);
    my $out = $proc.out.slurp(:close);
    my $err = $proc.err.slurp(:close);
    my $stats = $err.lines.first(*.contains('loop-kernel:')) // '';
    ok $out.lines.join(' ') eq 'code-object=20000 direct=20000 thread=20000'
        && $stats ~~ / 'entries=' (\d+) / && $0 >= 3,
        "every run's loop ran as a kernel ($stats)" or diag $out ~ $err;
}
else {
    skip 'loop-kernel stats are mutsu-only';
}
