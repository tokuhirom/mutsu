use Test;

# `$a OP $b` with two plain lexicals and a string comparison compiles to one
# fused op that compares both slots' plain Strs in place. Every value a local
# can hold, and every scope that changes what the operator means, keeps its
# answer, in straight-line code and in a hot loop the JIT compiles.

plan 24;

my $x = 'delta';
my $y = 'delt' ~ 'a';
my $z = 'echo';
ok  $x eq $y, 'eq';
nok $x ne $y, 'ne';
ok  $x lt $z, 'lt';
nok $z lt $x, 'lt that fails';
ok  $z gt $x, 'gt';
ok  $x le $y, 'le on equal strings';
ok  $x ge $y, 'ge on equal strings';
nok $x ge $z, 'ge that fails';

my $n = 10;
my $m = 9;
ok $n lt $m, 'Int locals compare as strings ("10" lt "9")';
my $a = <42>;
my $s = '42';
ok $a eq $s, 'an IntStr allomorph local';
my $j = 'a' | 'z';
my $k = 'm';
ok ?($j lt $k), 'a Junction local autothreads';
my $nfd = "e\x[301]";
my $nfc = "\x[e9]";
ok $nfd eq $nfc, 'graphemes compare after normalization';

{
    my $u;
    my $warned = False;
    CONTROL { when CX::Warn { $warned = True; .resume } }
    my $e = '';
    ok $u eq $e, 'an undefined local compares as the empty string';
    ok $warned, '... and warns as the unfused form does';
}

{
    multi sub infix:<lt>(Str $p, Str $q where 'magic') { 'user lt' }
    my $l = 'x';
    my $r = 'magic';
    is ($l lt $r), 'user lt', 'a user candidate in scope answers its case';
    my $r2 = 'y';
    is ($l lt $r2), True, '... and the core operator the rest';
}

my $c = 0;
for 1..2000 { $c++ if $x eq $y; $c-- if $x lt $y; $c += 2 if $x lt $z }
is $c, 6000, 'in a hot loop';

my @words = <pear apple fig>;
my $min = @words[0];
for @words -> $w { $min = $w if $w lt $min }
is $min, 'apple', 'a running minimum';

my $flip = 0;
my $v = 'b';
my $w = 'a';
for ^1000 -> $i {
    $flip++ if $v gt $w;
    $w = 'c' if $i == 499;
}
is $flip, 500, 'a slot that changes mid-loop';

my $num = 0;
my $sv = 'a';
for ^1000 -> $i {
    $num++ if $sv lt $w;
    $sv = 5 if $i == 499;
}
is $num, 1000, 'a slot that turns into an Int mid-loop';

ok 'a' lt 'b' && do { my $p = 'a'; my $q = 'b'; $p lt $q }, 'nested in an expression';

my $same = 'q';
ok $same eq $same, 'the same local on both sides';
nok $same lt $same, '... lt';
ok $same le $same, '... le';
