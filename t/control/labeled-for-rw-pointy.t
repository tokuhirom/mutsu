use Test;

# A labeled `for` is the ordinary `for` statement with a label: it must accept
# everything the unlabeled one does (Markit's `OUTERMOSTFOR: for @l <-> $l`),
# and `LABEL: do <statement>` labels a non-block `do` (LibGit2).

plan 5;

my @l = 1, 2, 3;
LBL:
for @l <-> $l {
    $l *= 2;
    next LBL if $l == 4;
}
is-deeply @l, [2, 4, 6], 'labeled for with a <-> rw pointy block writes through';

my @seen;
OUT: for 1..3 -> $i {
    for 1..3 -> $j {
        next OUT if $j == 2;
        @seen.push("$i$j");
    }
}
is @seen.join(','), '11,21,31', 'next LABEL from an inner loop';

my @p;
PH: for 1..4 { last PH if $^x == 3; @p.push($^x) }
is @p.join(','), '1,2', 'labeled for with placeholder parameters';

sub pick($which) {
    check: do given $which {
        when 'a' { 1 }
        when 'b' { 2 }
    }
}
is pick('b'), 2, 'label on a do-given statement';

my $r;
BLK: do { $r = 42 };
is $r, 42, 'label on a do block';
