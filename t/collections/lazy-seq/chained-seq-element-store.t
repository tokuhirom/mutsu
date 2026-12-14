use Test;

plan 7;

my @items = (1, 2).Seq, 3;
throws-like { @items[0][0] = 9 }, X::Assignment::RO,
    message => 'Cannot modify an immutable Int (1)',
    'a chained store refuses a bare Seq element';
isa-ok @items[0], Seq, 'the refused store preserves the sequence';

my @deep = [(1, 2).Seq, 3], 4;
throws-like { @deep[0][0][1] = 9 }, X::Assignment::RO,
    message => 'Cannot modify an immutable Int (2)',
    'a deeper chained store also refuses a bare Seq element';

my @source = 1, 2;
my @rows = @source.values, 3;
@rows[0][1] = 9;
is-deeply @source, [1, 9], 'a chained store writes through a Seq element cell';
isa-ok @rows[0], Seq, 'the writable element remains in a sequence';

my @lazy = (gather { take 1; take 2 }), 3;
throws-like { @lazy[0][1] = 9 }, X::Assignment::RO,
    message => 'Cannot modify an immutable Int (2)',
    'a chained store pulls a lazy sequence to the element it addresses';

my @positional = (1, 2).Seq, 3;
throws-like { @positional[0]<key> = 9 }, X::AdHoc,
    message => 'Type Seq does not support associative indexing.',
    'a sequence does not autovivify as a hash';
