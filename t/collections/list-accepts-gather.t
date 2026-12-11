use Test;

# A plain `gather` on either side of a list smartmatch is read and compared
# element-wise, so two separate gathers taking the same values match. From
# FileSystem::Parent's t/13-wanted-subdir-all.rakutest; expected values are
# rakudo 2026.11's (#21043).

plan 9;

my $left  = gather { take 1; take 2 };
my $right = gather { take 1; take 2 };
ok $left ~~ $right, 'two gathers with the same elements match';
ok (1, 2) ~~ (gather { take 1; take 2 }), 'list ~~ gather';
ok (gather { take 1; take 2 }) ~~ (1, 2), 'gather ~~ list';
ok (1, 2).Seq ~~ (gather { take 1; take 2 }), 'Seq ~~ gather';
my @a = 1, 2;
ok @a ~~ (gather { take 1; take 2 }), 'Array ~~ gather';
ok (gather { take 1; take 2; take 3 }) ~~ (1, **, 3), 'gather against a ** pattern';
nok (gather { take 1; take 3 }) ~~ (gather { take 1; take 2 }), 'a differing element does not match';
nok (gather { take 1 }) ~~ (gather { take 1; take 2 }), 'a differing length does not match';
nok (gather { take 1 }) ~~ Positional, 'a type matcher does not read the gather';
