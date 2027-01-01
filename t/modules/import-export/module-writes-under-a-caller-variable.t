# A module's routines write the module's `$n`, never the `$n` of the program
# that uses it, whatever that program's own code does with its variable.
use lib $?FILE.IO.parent(3).add('lib-file-scalars').absolute;
use ClashWrites;

my $n = 5;
sub reads-n { $n }
class Holds { method n { $n } }

my @names = <add-direct add-direct-arg add-bare add-code add-code-arg add-map add-map-arg add-loop add-iff
add-inner add-thread add-gath add-giv sub-direct sub-direct-arg sub-bare sub-code sub-code-arg
sub-map sub-map-arg sub-loop sub-iff sub-inner sub-thread sub-gath sub-giv mul-direct
mul-direct-arg mul-bare mul-code mul-code-arg mul-map mul-map-arg mul-loop mul-iff mul-inner
mul-thread mul-gath mul-giv inc-direct inc-direct-arg inc-bare inc-code inc-code-arg inc-map
inc-map-arg inc-loop inc-iff inc-inner inc-thread inc-gath inc-giv pre-direct pre-direct-arg
pre-bare pre-code pre-code-arg pre-map pre-map-arg pre-loop pre-iff pre-inner pre-thread
pre-gath pre-giv dec-direct dec-direct-arg dec-bare dec-code dec-code-arg dec-map dec-map-arg
dec-loop dec-iff dec-inner dec-thread dec-gath dec-giv set-direct set-direct-arg set-bare
set-code set-code-arg set-map set-map-arg set-loop set-iff set-inner set-thread set-gath set-giv
max-direct max-direct-arg max-bare max-code max-code-arg max-map max-map-arg max-loop max-iff
max-inner max-thread max-gath max-giv rep-direct rep-direct-arg rep-bare rep-code rep-code-arg
rep-map rep-map-arg rep-loop rep-iff rep-inner rep-thread rep-gath rep-giv cat-direct
cat-direct-arg cat-bare cat-code cat-code-arg cat-map cat-map-arg cat-loop cat-iff cat-inner
cat-thread cat-gath cat-giv dor-direct dor-direct-arg dor-bare dor-code dor-code-arg dor-map
dor-map-arg dor-loop dor-iff dor-inner dor-thread dor-gath dor-giv or-direct or-direct-arg
or-bare or-code or-code-arg or-map or-map-arg or-loop or-iff or-inner or-thread or-gath or-giv
meth-direct meth-direct-arg meth-bare meth-code meth-code-arg meth-map meth-map-arg meth-loop
meth-iff meth-inner meth-thread meth-gath meth-giv>;
my %expected = <
add-direct=3 add-direct-arg=3 add-bare=3 add-code=3 add-code-arg=3 add-map=5 add-map-arg=5
add-loop=5 add-iff=3 add-inner=3 add-thread=3 add-gath=3 add-giv=3 sub-direct=0 sub-direct-arg=0
sub-bare=0 sub-code=0 sub-code-arg=0 sub-map=-1 sub-map-arg=-1 sub-loop=-1 sub-iff=0 sub-inner=0
sub-thread=0 sub-gath=0 sub-giv=0 mul-direct=3 mul-direct-arg=3 mul-bare=3 mul-code=3
mul-code-arg=3 mul-map=9 mul-map-arg=9 mul-loop=9 mul-iff=3 mul-inner=3 mul-thread=3 mul-gath=3
mul-giv=3 inc-direct=2 inc-direct-arg=2 inc-bare=2 inc-code=2 inc-code-arg=2 inc-map=3
inc-map-arg=3 inc-loop=3 inc-iff=2 inc-inner=2 inc-thread=2 inc-gath=2 inc-giv=2 pre-direct=2
pre-direct-arg=2 pre-bare=2 pre-code=2 pre-code-arg=2 pre-map=3 pre-map-arg=3 pre-loop=3
pre-iff=2 pre-inner=2 pre-thread=2 pre-gath=2 pre-giv=2 dec-direct=0 dec-direct-arg=0 dec-bare=0
dec-code=0 dec-code-arg=0 dec-map=-1 dec-map-arg=-1 dec-loop=-1 dec-iff=0 dec-inner=0
dec-thread=0 dec-gath=0 dec-giv=0 set-direct=5 set-direct-arg=5 set-bare=5 set-code=5
set-code-arg=5 set-map=9 set-map-arg=9 set-loop=9 set-iff=5 set-inner=5 set-thread=5 set-gath=5
set-giv=5 max-direct=9 max-direct-arg=9 max-bare=9 max-code=9 max-code-arg=9 max-map=9
max-map-arg=9 max-loop=9 max-iff=9 max-inner=9 max-thread=9 max-gath=9 max-giv=9 rep-direct=11
rep-direct-arg=11 rep-bare=11 rep-code=11 rep-code-arg=11 rep-map=1111 rep-map-arg=1111
rep-loop=1111 rep-iff=11 rep-inner=11 rep-thread=11 rep-gath=11 rep-giv=11 cat-direct=11
cat-direct-arg=11 cat-bare=11 cat-code=11 cat-code-arg=11 cat-map=111 cat-map-arg=111
cat-loop=111 cat-iff=11 cat-inner=11 cat-thread=11 cat-gath=11 cat-giv=11 dor-direct=1
dor-direct-arg=1 dor-bare=1 dor-code=1 dor-code-arg=1 dor-map=1 dor-map-arg=1 dor-loop=1
dor-iff=1 dor-inner=1 dor-thread=1 dor-gath=1 dor-giv=1 or-direct=1 or-direct-arg=1 or-bare=1
or-code=1 or-code-arg=1 or-map=1 or-map-arg=1 or-loop=1 or-iff=1 or-inner=1 or-thread=1
or-gath=1 or-giv=1 meth-direct=2 meth-direct-arg=2 meth-bare=2 meth-code=2 meth-code-arg=2
meth-map=3 meth-map-arg=3 meth-loop=3 meth-iff=2 meth-inner=2 meth-thread=2 meth-gath=2
meth-giv=2
>.map({ .split('=', 2).Slip });

say "1..{@names.elems}";
for @names.kv -> $i, $name {
    my &routine = ::("&$name");
    my $arity = $name.ends-with('-arg');
    my @seen;
    for ^3 { back(); @seen.push($arity ?? routine(7) !! routine()); @seen.push(now-is()) }
    my $got = @seen.unique.join(',');
    my $mine = "$n {reads-n()} {Holds.n}";
    my $ok = $got eq %expected{$name} && $mine eq '5 5 5';
    say "{$ok ?? 'ok' !! 'not ok'} {$i + 1} - $name";
    say "# got $got, expected %expected{$name}; the program's own: $mine" unless $ok;
    $n = 5;
}
