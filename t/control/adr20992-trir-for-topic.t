# ADR-20992 B.2: a TRIR routine runs `for EXPR { ... }` with the implicit
# topic -- JSON::Fast's `pretty-*` / `unpretty-*` helpers -- instead of
# declining the routine. A plain List / Array is read in place; anything else
# is iterated through its `.iterator`, so a lazy `.map` or a gather keeps its
# interleaving with the body. The topic aliases an Array's element, and a
# List's element stays immutable, as on the untyped path.
#
# Pinned: TRIR on == TRIR off == the transcript (checked against rakudo); the
# loopers are accepted and run in TRIR, so the agreement is not vacuous.
use Test;

plan 5;

my $fixture = $?FILE.IO.parent(2).add('fixtures/trir-for-topic.raku').Str;
sub transcript(%extra-env) {
    my %env = %*ENV;
    %env{$_} = %extra-env{$_} for %extra-env.keys;
    my $proc = run($*EXECUTABLE, $fixture, :out, :err, :%env);
    my $out = $proc.out.slurp(:close);
    my $err = $proc.err.slurp(:close);
    ($proc.exitcode, $out, $err)
}

my ($on-code, $on-out, $on-err) = transcript({ MUTSU_TRIR_DUMP => '1', MUTSU_VM_STATS => '1' });
my ($off-code, $off-out, $off-err) = transcript({ MUTSU_TRIR => 'off' });

is $on-code, 0, 'the fixture runs clean with TRIR on'
    or diag "stderr was:\n$on-err";
is $off-code, 0, 'the fixture runs clean with TRIR off'
    or diag "stderr was:\n$off-err";
is $on-out, $off-out, 'TRIR and the untyped path agree';

is $on-out, q:to/END/, 'the transcript carries the expected answers';
    render => [4,5,]a=1;b=2;c=3;[1,2,][1,2,3,]246[1,2,][3,6,][][1,2,][3,]<7 8>
    log => b4,b5,b1,b2,b3,b1,b2,b1,b2,b3,m1,b2,m2,b4,m3,b6,g1,b1,g2,b2,t1,b3,t2,b6,b1,b2,b3,b7 8
    alias => 100,200
    immutable => Cannot modify an immutable Int (1)
    render => [4,5,]a=1;b=2;c=3;[1,2,][1,2,3,]246[1,2,][3,6,][][1,2,][3,]<7 8>
    log => b4,b5,b1,b2,b3,b1,b2,b1,b2,b3,m1,b2,m2,b4,m3,b6,g1,b1,g2,b2,t1,b3,t2,b6,b1,b2,b3,b7 8
    alias => 100,200
    immutable => Cannot modify an immutable Int (1)
    END

my @loopers = <walk pairs nested bump-all>;
my @accepted = $on-err.lines.map({ m/^ 'trir: ' (\S+) ' accepted'/ ?? ~$0 !! Empty }).grep(* (elem) @loopers).unique;
my $stats = $on-err.lines.first(*.contains('] trir: entries=')) // '';
my %n = $stats.comb(/ <[\w-]>+ '=' \d+ /).map({ .split('=') }).map({ .[0] => .[1].Int });
ok @accepted.sort.List eqv @loopers.sort.List && %n<completed> >= 20 && %n<bails> == 0,
    'the loopers are accepted into TRIR and run there'
    or diag "accepted: @accepted[]; trir stats line was: '$stats'";
