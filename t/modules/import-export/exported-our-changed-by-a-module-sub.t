use Test;
use lib 't/lib';

plan 22;

# The exported `our` variables of a module file without a package, imported in
# a block: what a sub of the module does to them is seen on both sides, and
# its `temp` and `let` are undone on both.

{
    use ExportedOurChanged;
    sub here { "$v @a[] {%h.raku} {$o<k>}" }
    my $start = '1 1 2 {:k(1)} 1';

    is temps(), '3 9 9 {:z(1)} 1', 'temp';
    is here(), $start, '... is over in the block';
    is seen(), $start, '... and in the module';
    dies-ok { temps-and-dies() }, 'temp in a sub that dies';
    is here(), $start, '... is over too';
    is temp-changes(), '4 1 2 5 {:k(1)} 1', 'temp, and a change after it';
    is here(), $start, '... is over';
    is temp-twice(), 3, 'a temp inside a temp';
    is seen(), $start, '... is over';
    is temp-elements(), '1 9 2 {:k(8)} 1', 'temp of elements';
    is here(), $start, '... is over';
    lets();
    is here(), $start, 'let of a sub that fails';
    lets-stay();
    is here(), '5 1 2 {:k(1)} 1', 'let of one that does not';
    reset();
    is here(), $start, 'whole assignments';
    is elements(), '1 9 2 {:k(8)} 7', 'stores to elements';
    is here(), '1 9 2 {:k(8)} 7', '... are seen in the block';
    reset();
    is slices(), '1 8 9 {:q(2)} 1', 'slices and :delete';
    is here(), '1 8 9 {:q(2)} 1', '... are seen in the block';
    reset();
    is increments(), '4 1 3 {:k(5)} 1', 'increments and `+=`';
    is here(), '4 1 3 {:k(5)} 1', '... are seen in the block';
    reset();
    appends();
    is here(), '12 1 2 {:k(1)} 1', '`~=`';
    reset();
    is here(), $start, 'and back';
}
