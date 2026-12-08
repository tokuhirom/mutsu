use Test;

# A bare `&` assignment target is an anonymous variable that holds the code;
# the statement's value is that code (ArrayHash's
# `sub want($key) { & = { .defined && .key eqv $key } }`, found by the REA-only
# ecosystem sweep).

plan 4;

sub want($key) { & = { .defined && .key eqv $key } }
ok want('a')((a => 1)), 'the returned block matches';
nok want('a')((b => 1)), 'and rejects';
isa-ok want('x'), Block, 'the statement value is the block';

my $n = 0;
sub counter { & = { $n++ } }
counter()() for ^3;
is $n, 3, 'each call returns a working closure';
