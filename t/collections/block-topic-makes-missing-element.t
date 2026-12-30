use v6;
use Test;

plan 6;

# A block writes its topic into an element that did not exist yet.

{
    my @d = 1, 2;
    my $x := @d[3];
    my $seen;
    { $_ = 5; $seen = @d.elems }($x);
    is $seen, 4, 'the element is there while the block runs';
    is @d[3], 5, '... and after it';
}
{
    my @d = 1, 2;
    my $x := @d[3];
    my &c = { $_ = 5; @d = 1, };
    c($x);
    is-deeply @d, [1,], 'an assignment to the Array in the block stays';
}
{
    my @d = 1, 2;
    @d[3] orelse { $_ = 5; @d = 1, };
    is-deeply @d, [1,], '... in the block of orelse too';
}
{
    my %h = a => 1;
    my $x := %h<z>;
    my $seen;
    { $_ = 5; $seen = %h<z> }($x);
    is $seen, 5, 'a missing key of a hash';
    is-deeply %h, {a => 1, z => 5}, '... which stays';
}
