use Test;

# `.Supply` on a Supply is the supply itself.

plan 5;

my $list = Supply.from-list(1, 2, 3);
ok $list.Supply === $list, 'of a finite supply';
is $list.Supply.WHICH, $list.WHICH, '... with the same identity';
my $demand = supply { emit 1 };
ok $demand.Supply === $demand, 'of an on-demand supply';
my $live = Supplier.new.Supply;
ok $live.Supply === $live, 'of a live supply';
ok $list.map(* + 1).Supply !=== $list, 'a stage is another supply';
