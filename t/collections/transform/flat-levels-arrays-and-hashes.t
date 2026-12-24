use Test;

# https://github.com/tokuhirom/mutsu/issues/23679

plan 16;

is-deeply (1, [2, [3]]).flat(1), (1, 2, $[3]).Seq, 'flat(1) flattens an array in a list';
is-deeply (1, [2, [3]]).flat(2), (1, 2, $[3]).Seq, '… but not the elements of that array';
is-deeply ([1, 2], [3, 4]).flat(1), (1, 2, 3, 4).Seq, 'every array of the list';
is-deeply (1, [2, (3, 4)]).flat(1), (1, 2, $(3, 4)).Seq, 'a list in an array is an item';
is-deeply (1, (2, [3, 4])).flat(1), (1, 2, [3, 4]).Seq, 'the level counts arrays too';
is-deeply (1, (2, [3, 4])).flat(2), (1, 2, 3, 4).Seq, '… and two levels reach the inner one';
is-deeply (1, $[2, 3]).flat(1), (1, $[2, 3]).Seq, 'an itemized array stays whole';

my @a = 1, [2, 3];
is-deeply (@a, 4).flat(1), (1, $[2, 3], 4).Seq, 'an array variable';
is-deeply (@a, 4).flat(*), (1, $[2, 3], 4).Seq, '… with every level';
is (@a, 4).flat(0).elems, 2, 'flat(0) flattens nothing';

my %h = a => 1;
is-deeply (1, %h).flat(1), (1, :a(1)).Seq, 'a hash flattens to its pairs';
is-deeply (1, (2, { a => 1 })).flat(1), (1, 2, { a => 1 }).Seq, '… within the level';
is (1, $%h).flat(1).elems, 2, 'an itemized hash stays whole';
isa-ok (1, $%h).flat(1)[1], Hash, '… as a Hash';

is-deeply [{ a => 1 }, 2].flat(:hammer), (:a(1), 2).Seq, ':hammer flattens a hash in an array';
is-deeply (1, $(2, $(3, 4))).flat(1, :hammer), (1, 2, $(3, 4)).Seq, ':hammer with a level';
