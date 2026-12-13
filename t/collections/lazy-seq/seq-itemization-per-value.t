use Test;

# A Seq's itemization lives on the handle, not on the body its handles share
# (ADR-21448): a bare handle of a `$`-held Seq is sunk, an item one is not,
# and `.item` retags without pulling (#21448, #21556).

plan 14;

class Counter does Iterator {
    has $.pulled is rw = 0;
    method pull-one { ++$!pulled > 3 ?? IterationEnd !! $!pulled }
}

sub pulled(&statement) {
    my $it = Counter.new;
    my $s = Seq.new($it);
    statement($s);
    $it.pulled
}

class K {
    has $.s;
    method dself { $!s.Seq }
}

is pulled(-> $s { K.new(:$s).s; 1 }), 4,
    'a generated accessor answers the Seq decontainerized, so it is sunk';
is pulled(-> $s { K.new(:$s).dself; 1 }), 4,
    'a user method answering $!s.Seq is sunk';
is pulled(-> $s { $s.item; 1 }), 0, '$s.item; is not sunk';
is pulled(-> $s { my $t = $s.item; 1 }), 0, '.item does not pull the Seq';

{
    my $it = Counter.new;
    my $s = Seq.new($it);
    my $t = $s.item;
    is $t.raku, '$((1, 2, 3).Seq)', 'reading the .item answer reifies it';
    is $t.elems, 3, 'and it has the elements';
}

{
    my @seen;
    for (1, 2, 3).map(* * 2).item { @seen.push: $_ }
    is @seen.elems, 1, 'for over an .item Seq runs once';
    isa-ok @seen[0], Seq, 'with the Seq as its topic';
    is @seen[0].List, (2, 4, 6), 'which still has the elements';
}

{
    my $seq = (1, 2, 3).map(* + 1);
    is "{$seq.item}", '2 3 4', 'interpolating an unpulled .item Seq';
    is $seq.item.Str, '2 3 4', '.Str of it';
}

{
    my $zip;
    my $it = Counter.new;
    do { $zip = Seq.new($it) };
    is $it.pulled, 0, 'a sunk do block ending in $zip = SEQ does not pull it';
    is $zip.raku, '$((1, 2, 3).Seq)', 'and $zip still reads it';
}

{
    my $a;
    my @x = do { $a = [1, 2] };
    is @x.elems, 1, 'a block ending in $a = [...] yields the container';
}
