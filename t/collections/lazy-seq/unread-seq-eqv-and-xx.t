use v6;
use Test;

# Reading an unread Seq no more than Rakudo does (#24307).

plan 9;

{
    my $n = 0;
    my $s = (1..3).map({ $n++; $_ });
    nok $s eqv (1, 2, 3), 'a Seq is not eqv a List';
    is $n, 0, 'which reads nothing';
    is-deeply $s.List, (1, 2, 3), 'and leaves the Seq to be read';
}
nok (1, 2) eqv [1, 2], 'a List is not eqv an Array';
ok (1, 2).Seq eqv (1, 2).Seq, 'two equal Seqs are eqv';
{
    my $s = (1, 1, 2).map({ $_ });
    is ($s, (1, 1, 2), $s).unique(:with(&[eqv])).elems, 2, '.unique(:with(&[eqv])) over Seqs';
}
{
    my class I does Iterator {
        has $.i = 0;
        method pull-one { $!i < 2 ?? ++$!i !! IterationEnd }
    }
    is-deeply (Seq.new(I.new) xx 2).map(*.List).List, ((1, 2), (1, 2)),
        'xx keeps the elements of a Seq over an iterator';
}
{
    my $n = 0;
    my @r = (1..2).map({ $n++; $_ }) xx 2;
    is @r.elems, 2, 'xx over a .map';
    is-deeply @r.map(*.List).List, ((1, 2), (1, 2)), 'each holds the elements';
}
