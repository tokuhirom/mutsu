use Test;
plan 7;

# A block-declared sub called by name while the program also mentions
# CALLER::LEXICAL (which links the sub's frame to its declaring block).
sub peek() { CALLER::LEXICAL::<$nothing> }

my $i = 100;
{
    my $i = 0;
    sub bump() { my &c = { $i++ }; c() }
    bump();
    is $i, 1, 'closure in a block-declared sub increments the block variable';
    sub set7() { my &c = { $i = 7 }; c() }
    set7();
    is $i, 7, 'closure assigns the block variable';
    sub add3() { my &c = { $i += 3 }; c() }
    add3();
    is $i, 10, 'closure op-assigns the block variable';
    sub readit() { my &c = { $i }; c() }
    is readit(), 10, 'closure reads the block variable';
    sub nested() { my &c = { my &d = { $i++ }; d() }; c() }
    nested();
    is $i, 11, 'nested closure steps the block variable';
    sub viamap() { (1..3).map({ $i++ }).eager }
    viamap();
    is $i, 14, 'map block in the sub steps the block variable';
}
is $i, 100, 'the outer variable is untouched';
