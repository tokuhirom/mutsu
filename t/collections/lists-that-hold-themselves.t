use Test;

# A list that holds itself through a Slip or a Seq of its own elements is
# printed once and then named (#25773).

plan 8;

sub named($text) { $text.subst(/\d\d\d+/, 'N', :g) }

{
    my @l = 1, 2;
    @l[0] = @l.Slip;
    is named(@l.gist), '[(\Slip_N = (Slip_N 2)) 2]', '.gist of an array that holds its own Slip';
    is named(@l.raku), '[slip(my \List_N = (slipList_N, 2)), 2]', '.raku of an array that holds its own Slip';
    is named((@l,).gist), '([(\Slip_N = (Slip_N 2)) 2])', '.gist of a list around it';
}
{
    my @l = 1, 2;
    my $s = @l.Slip;
    @l[0] = $s;
    is named($s.gist), '(\Slip_N = (Slip_N 2))', '.gist of the Slip';
    is named($s.raku), 'slip(my \List_N = $(slipList_N, 2))', '.raku of the Slip';
}
{
    my @l = 1, 2;
    my $s = @l.Seq;
    @l[0] = $s;
    is named(@l.gist), '[(\List_N = (List_N 2)) 2]', '.gist of an array that holds its own Seq';
}

# Rakudo does not end here.
if $*RAKU.compiler.name eq 'rakudo' {
    skip 'the text of a list that holds itself', 2;
}
else {
    my @l = 1, 2;
    @l[0] = @l.Slip;
    ok @l.Str.chars > 0, '.Str of an array that holds its own Slip ends';
    my @m = 1, 2;
    @m[0] = @m.Slip;
    ok @l eqv @m, 'eqv of two such arrays ends';
}
