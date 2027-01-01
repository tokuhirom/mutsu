# A module's routine called with no argument, and routines that write a `my`
# of the file (#26018): one table of calls, each made often enough to run on
# every tier. TAP is printed by hand, since `use Test` turns tiers off.
# Every expected line is rakudo's own answer.
use lib $?FILE.IO.parent(3).add('lib-file-scalars').absolute;
use FileScalars;

my $n = 'outer';
my $i = 'oi';
my $s = 'os';
my @expected = q:to/END/.lines;
inc: 0 1 2 .. 248 249
pre: 251 252 253 .. 499 500
dec: 500 499 498 .. 252 251
add: 252 254 256 .. 748 750
add-neg: 749 748 747 .. 501 500
addrat: 500.5 501 501.5 .. 624.5 625
asg: 3 3 3 .. 3 3
get: 3 3 3 .. 3 3
ti: 1 2 3 .. 249 250
tbad: ERR X::TypeCheck::Assignment ERR X::TypeCheck::Assignment ERR X::TypeCheck::Assignment .. ERR X::TypeCheck::Assignment ERR X::TypeCheck::Assignment
tadd: 251 252 253 .. 499 500
taddbad: ERR X::TypeCheck::Assignment ERR X::TypeCheck::Assignment ERR X::TypeCheck::Assignment .. ERR X::TypeCheck::Assignment ERR X::TypeCheck::Assignment
ti2: 501 502 503 .. 749 750
cat: 1 2 3 .. 249 250
undef: 1 2 3 .. 2 3
undefadd: 3 5 7 .. 5 7
natinc: 9223372036854775807 -9223372036854775808 -9223372036854775807 .. -9223372036854775808 -9223372036854775807
biginc: 9223372036854775807 9223372036854775808 9223372036854775809 .. 9223372036854775809 9223372036854775810
udec: 0 ERR X::TypeCheck::Assignment ERR X::TypeCheck::Assignment .. ERR X::TypeCheck::Assignment ERR X::TypeCheck::Assignment
coer: 13 13 13 .. 13 13
dflt: 43 43 43 .. 43 43
frac: 2.5 3.5 4.5 .. 250.5 251.5
strinc: ba bb bc .. ko kp
cinc: ERR X::Multi::NoMatch ERR X::Multi::NoMatch ERR X::Multi::NoMatch .. ERR X::Multi::NoMatch ERR X::Multi::NoMatch
tinc: ERR X::Multi::NoMatch ERR X::Multi::NoMatch ERR X::Multi::NoMatch .. ERR X::Multi::NoMatch ERR X::Multi::NoMatch
binc: 4 5 6 .. 252 253
oinc: 2 3 4 .. 250 251
rinc: 2 3 4 .. 250 251
winc: 2 3 4 .. ERR X::TypeCheck::Assignment ERR X::TypeCheck::Assignment
shadow: 101 101 101 .. 101 101
shadowp: 6 6 6 .. 6 6
ro: ERR X::Multi::NoMatch ERR X::Multi::NoMatch ERR X::Multi::NoMatch .. ERR X::Multi::NoMatch ERR X::Multi::NoMatch
nested: 2 2 2 .. 2 2
blk: 756 759 762 .. 1500 1503
clos: 1505 1507 1509 .. 2001 2003
par: 200 400 .. 200 400
rec: 2007 2011 2015 .. 2999 3003
topic: 3004 3005 3006 .. 3252 3253
minmax: 9000 9000 9000 .. 9000 9000
listy: 2 2 2 .. 2 2
evaly: 9001 9002 9003 .. 9019 9020
rebind: 6 6 6 .. 6 6
after: 9020 9021 9022 .. 9268 9269
strstep: zz aaa aab .. ajn ajo
undefstep: 0 1 2 .. 248 249
outeroios
END
my $test = 0;
say "1..{@expected.elems}";

sub check($got) {
    my $want = @expected[$test++];
    my $ok = $got eq $want;
    say ($ok ?? 'ok' !! 'not ok'), " $test - {$want.split(':').head}";
    note "# got:      $got\n# expected: $want" unless $ok;
}

sub chk($l, &c, $times = 250) {
    my @r;
    for ^$times {
        @r.push: (try c()) // ($! ?? "ERR {$!.^name.subst(/'+'.*/, '')}" !! 'undef');
    }
    check "$l: {@r.head(3).join(' ')} .. {@r.tail(2).join(' ')}";
}

chk 'inc', { inc };
chk 'pre', { pre() };
chk 'dec', { dec };
chk 'add', { add(2) };
chk 'add-neg', { add(-1) };
chk 'addrat', { add(0.5) };
chk 'asg', { asg(3) };
chk 'get', { get };
chk 'ti', { ti };
chk 'tbad', { tbad };
chk 'tadd', { tadd(1) };
chk 'taddbad', { tadd(1.5) };
chk 'ti2', { ti };
chk 'cat', { cat('a').chars };
chk 'undef', { undefi }, 3;
chk 'undefadd', { undefadd }, 3;
chk 'natinc', { natinc }, 3;
chk 'biginc', { biginc }, 4;
chk 'udec', { udec }, 4;
chk 'coer', { coer };
chk 'dflt', { dflt };
chk 'frac', { frac };
chk 'strinc', { strinc };
chk 'cinc', { cinc };
chk 'tinc', { tinc };
chk 'binc', { binc };
chk 'oinc', { oinc };
chk 'rinc', { rinc };
chk 'winc', { winc }, 6;
chk 'shadow', { shadow };
chk 'shadowp', { shadowp(5) };
chk 'ro', { ro(5) };
chk 'nested', { nested };
chk 'blk', { blk };
chk 'clos', { clos };
chk 'par', { par }, 2;
chk 'rec', { rec(3) };
chk 'topic', { viatopic };
chk 'minmax', { minmax(9000) };
chk 'listy', { listy }, 4;
chk 'evaly', { evaly }, 20;
chk 'rebind', { rebind }, 4;
chk 'after', { inc };
asg('zz');
chk 'strstep', { inc };
asg(Any);
chk 'undefstep', { inc };
check "$n$i$s";
