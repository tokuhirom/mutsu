use Test;
use lib 'roast/packages/Test-Helpers';
use Test::Util;

plan 5;

# A module the `-I lib` repository loads belongs to a distribution synthesized
# from that directory. Its `meta<resources>` lists the resource NAMES, as
# rakudo's does (Raku::Elements maps `.starts-with` over it, #21440), while
# `%?RESOURCES` still answers each with its file.
my $dist = make-temp-dir;
$dist.add('lib').mkdir;
$dist.add('resources').mkdir;
$dist.add('resources/groups').mkdir;
$dist.add('resources/groups/G1').spurt("g1\n");
$dist.add('resources/tags').mkdir;
$dist.add('resources/tags/t1').spurt("t1\n");
$dist.add('META6.json').spurt(
    '{"name":"SynthRes","version":"0.1","provides":{"SynthRes":"lib/SynthRes.rakumod"},'
    ~ '"resources":["groups/G1","tags/t1"]}');
$dist.add('lib/SynthRes.rakumod').spurt(q:to/MOD/);
    unit module SynthRes;
    my constant resources = $?DISTRIBUTION.meta<resources>;
    my constant @groups = resources.map: { .substr(7) if .starts-with('groups/') };
    our sub groups() { @groups }
    our sub kind()   { resources.^name }
    our sub names()  { resources.sort.join(',') }
    our sub g1()     { %?RESOURCES<groups/G1>.slurp }
    MOD
$dist.add('main.raku').spurt(
    "use SynthRes;\nsay SynthRes::kind;\nsay SynthRes::names;\nsay SynthRes::groups;\nprint SynthRes::g1;\n");

my $proc = run $*EXECUTABLE, '-I', 'lib', 'main.raku', :cwd($dist), :out, :err;
my @out = $proc.out.slurp(:close).lines;
like @out[0], /List|Array/, 'meta<resources> is a list';
is @out[1], 'groups/G1,tags/t1', 'of the resource names';
is @out[2], '(G1)', 'which map as strings';
is @out[3], 'g1', '%?RESOURCES still reads the file';
is $proc.exitcode, 0, 'exits cleanly';
