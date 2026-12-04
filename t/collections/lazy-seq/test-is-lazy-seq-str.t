use Test;

plan 5;

my $runs = 0;
my $seq = (1..3).lazy.map({ $runs++; $_ });
is $seq, '...', 'Test::is compares a lazy Seq by its Str placeholder';
is $runs, 0, 'string comparison does not pull the lazy Seq';
nok $seq eq '1 2 3', 'eq does not compare the Seq elements';
ok $seq ne '1 2 3', 'ne uses the same lazy Str coercion';
is (1..3).Seq, '1 2 3', 'an eager Seq still compares by its elements';
