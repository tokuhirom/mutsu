use v6;
use Test;

# `&?BLOCK` in a block that runs in place: a bare block, `given`, `do`, `try`,
# a phaser (#24339).

plan 29;

sub kinds {
    my @got;
    { @got.push: 'bare ' ~ &?BLOCK.^name }
    given 1 { @got.push: 'given ' ~ &?BLOCK.^name }
    given 1 { when 1 { @got.push: 'when ' ~ &?BLOCK.^name } }
    do { @got.push: 'do ' ~ &?BLOCK.^name }
    try { @got.push: 'try ' ~ &?BLOCK.^name }
    quietly { @got.push: 'quietly ' ~ &?BLOCK.^name }
    once { @got.push: 'once ' ~ &?BLOCK.^name }
    react { @got.push: 'react ' ~ &?BLOCK.^name }
    ENTER { @got.push: 'ENTER ' ~ &?BLOCK.^name }
    @got
}
for kinds() -> $kind {
    ok $kind.ends-with(' Block'), "$kind";
}

# These blocks are a part of the block around them.
sub parts {
    my @got;
    if 1 { @got.push: 'if ' ~ &?BLOCK.^name }
    if 0 { } else { @got.push: 'else ' ~ &?BLOCK.^name }
    unless 0 { @got.push: 'unless ' ~ &?BLOCK.^name }
    with 1 { @got.push: 'with ' ~ &?BLOCK.^name }
    my $n = 0;
    while $n++ < 1 { @got.push: 'while ' ~ &?BLOCK.^name }
    loop { @got.push: 'loop ' ~ &?BLOCK.^name; last }
    @got
}
for parts() -> $kind {
    ok $kind.ends-with(' Sub'), "$kind";
}
class A { method m { if 1 { &?BLOCK.^name } } }
is A.m, 'Method', '`if` in a method';

{
    my $n = 0;
    { $n++; &?BLOCK() if $n < 3 }
    is $n, 3, 'a bare block calls itself';
}
{
    my @seen;
    given 5 { @seen.push: $_; &?BLOCK($_ + 1) if @seen < 3 }
    is @seen, (5, 6, 7), '`given` calls its block with another topic';
}
{
    my @seen;
    given 5 -> $x { @seen.push: $x; &?BLOCK($x + 1) if @seen < 3 }
    is @seen, (5, 6, 7), 'and with another argument';
}
{
    my $n = 0;
    try { $n++; &?BLOCK() if $n < 3 }
    is $n, 3, '`try`';
}
{
    my $n = 0;
    my $r = do { $n++; $n < 3 ?? &?BLOCK() !! $n };
    is $r, 3, 'the value of `do`';
}
{
    ok &?BLOCK === &?BLOCK, 'one block answers with one object';
}
{
    my &again;
    my $n = 0;
    { &again = &?BLOCK; $n++ }
    again();
    is $n, 2, 'the block can be called later';
}

sub fact($n) { $n < 2 ?? 1 !! $n * &?BLOCK($n - 1) }
is fact(5), 120, 'a sub calls itself';
sub fact2($n) { if $n < 2 { 1 } else { $n * &?BLOCK($n - 1) } }
is fact2(5), 120, 'from an `if` too';
class B { method f($n) { $n < 2 ?? 1 !! $n * &?BLOCK(self, $n - 1) } }
is B.f(5), 120, 'a method';
my &pointy = -> $n { if $n < 2 { 1 } else { $n * &?BLOCK($n - 1) } };
is pointy(5), 120, 'a pointy block';

sub early($n) { { return 'early' if $n; my $b = &?BLOCK }; 'late' }
is early(1), 'early', '`return` leaves the routine';
is early(0), 'late', 'and the block ends';
