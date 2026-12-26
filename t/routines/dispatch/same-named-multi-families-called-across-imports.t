use v6;
use Test;
use lib 't/lib';

# Calls that see two multi families of one name (#23099).

plan 17;

{
    use SameNamedFamily::First;
    my $second = do { use SameNamedFamily::Second; first-family()('s') };
    is $second, 'first str', "a family's code value keeps its candidates where another is imported";
    {
        use SameNamedFamily::Second;
        is first-family()(1), 'first 1', '... for every candidate';
        is first-family()(1), 'first 1', '... on a repeated call';
        my &kept = first-family();
        is kept(2), 'first 2', '... kept in a variable';
        is second-family()(3), 'second 3', '... and so does the imported one';
        is <a b>.map(first-family()).join(','), 'first str,first str', '... as a callback';
    }
}

{
    use SameNamedFamily::First;
    use SameNamedFamily::Second;
    throws-like { fampick(1) }, X::Multi::Ambiguous,
        'two imports in one scope: a call both families take is ambiguous';
    is first-calls(1), 'first 1', "... but a module's own call is not";
    is second-calls(1), 'second 1', "... in either module";
}

{
    use SameNamedFamily::First;
    multi sub fampick(Rat:D $a) { "script $a" }
    is fampick(1.5), 'script 1.5', "a block's own candidate joins the imported family";
    is first-calls(1.5), 'script 1.5', "... for the module's calls too";
    is first-frame-calls(1.5), 'script 1.5', "... and for a call of the module that uses callframe";
    is first-frame-calls(1), 'first 1', "... which still reaches the module's own candidate";
}

{
    multi sub unit-family(Int $a) { 'int' }
    is unit-family(1), 'int', 'a family of one block';
}

multi sub of-unit(Int $a) { 'int' }
sub calls-unit($x) { of-unit($x) }
sub calls-unit-frame($x) { my $frame = callframe; of-unit($x) }
{
    multi sub of-unit(Rat $a) { 'rat' }
    is of-unit(1.5), 'rat', "a block's candidate joins the unit's family for the block";
    dies-ok { calls-unit(1.5) }, "... and not for a routine outside the block";
    dies-ok { calls-unit-frame(1.5) }, "... nor for one that uses callframe";
}
