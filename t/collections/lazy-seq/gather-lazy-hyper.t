use Test;

plan 8;

{
    my $counter = 0;
    my $test := gather { for 1 .. 5 { $counter++; take $_ } };
    is($test[0], 1, 'gather indexing only pulls the first element');
    is($counter, 1, 'gather remains lazy until more elements are requested');
}

{
    my $counter = 0;
    my $test := hyper gather { for 1 .. 5 { $counter++; take $_ } };
    is($test.sort.values, <1 2 3 4 5>, 'hyper gather materializes all values');
    is($counter, 5, 'hyper gather evaluates the whole source');
}

{
    my $count = 0;
    my $list := (gather { $count++; take 1; $count++; take 2 }).List;
    is $count, 0, 'List conversion leaves the gather deferred';
    is $list.elems, 2, 'a named lazy List can be counted';
    is $count, 2, 'counting retains writes from the gather body';
}

{
    my $count = 0;
    my $sum = (gather { $count++; take 1; $count++; take 2 }).List.race.sum;
    is $count, 2, 'racing an inline lazy List retains gather writes';
}
