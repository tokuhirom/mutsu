use Test;

# Supply stages: a finished stage stops the block it takes from, and what the
# combinators answer (#23525).
plan 27;

{
    my $n = 0;
    my $s = supply { for 1..100 { $n++; emit $_ } };
    $s.head(2).tap({;});
    is $n, 3, 'head(2) ends a supply block at its next emit';
}

{
    my ($n, $m) = 0, 0;
    my $s = supply { for 1..100 { $n++; emit $_ } };
    $s.map({ $m++; $_ }).head(2).tap({;});
    is "$n $m", '3 2', 'also through a map between them';
}

{
    my $n = 0;
    my $s = supply { for 1..100 { $n++; emit $_ } };
    is-deeply $s.head(2).list, (1, 2), 'head(2).list';
    is $n, 3, '... stops the block';
}

{
    my $n = 0;
    my $s = supply { for 1..100 { $n++; emit $_ } };
    my @got;
    react { whenever $s.head(2) { @got.push: $_ } }
    is-deeply @got, [1, 2], 'a whenever over head(2)';
    is $n, 3, '... stops the block';
}

{
    my $n = 0;
    my $left = False;
    my $s = supply { LEAVE $left = True; for 1..100 { $n++; emit $_ } };
    $s.head(2).tap({;});
    is-deeply ($n, $left), (3, True), 'the LEAVE phaser of the stopped block runs';
}

{
    my $n = 0;
    my $quit;
    my $s = supply { for 1..100 { $n++; emit $_ } };
    $s.map({ die "x" if $_ == 2; $_ }).tap({;}, quit => { $quit = .message });
    is "$n $quit", '3 x', 'a dying mapper stops the block too';
}

{
    my $n = 0;
    my $s = Supply.on-demand(-> $p { for 1..100 { $n++; $p.emit($_) }; $p.done });
    $s.head(2).tap({;});
    is $n, 100, 'an on-demand producer runs to its end';
}

is-deeply supply { for 1..* { emit $_ } }.head(3).list, (1, 2, 3),
    'head(3) of an endless block';
is-deeply supply { my $i = 0; loop { emit $i++ } }.grep(* %% 2).map(* + 1).head(3).list,
    (1, 3, 5), 'head(3) of a grep and a map over an endless block';

is-deeply Supply.from-list([1, [2, 3]]).flat.list, (1, 2, 3), 'flat of an itemized inner array';
is-deeply Supply.from-list([1, [2, [3]]], 5).flat.list, (1, [2, [3]], 5), 'flat takes one level away';
is-deeply Supply.from-list([[],]).flat.list, (), 'flat of an empty array';
is-deeply Supply.from-list(1..3, 7).flat.list, (1, 2, 3, 7), 'flat of a range';

is-deeply Supply.from-list(-3, 1, 2).sort(*.abs).list, (1, 2, -3), 'sort by a key';
is-deeply Supply.from-list(-3, 1, 2).sort({ $^b <=> $^a }).list, (2, 1, -3), 'sort by a comparator';
is-deeply Supply.from-list(3, 1, 2).sort.list, (1, 2, 3), 'sort';

{
    my $s = Supply.from-list(1, 2);
    ok $s.merge === $s, 'merge with nothing else is the supply itself';
    ok $s.zip === $s, 'so is zip';
    ok $s.zip-latest === $s, 'and zip-latest';
    nok $s.flat === $s, 'flat is a new supply';
    nok $s.unique === $s, 'so is unique';
    nok $s.elems === $s, 'and elems';
    nok Supply.from-list(1) === Supply.from-list(1), 'two supplies of equal values are two objects';
}

{
    my @got;
    Supply.from-list(Supply.from-list(1, 2), Supply.from-list(3)).migrate.tap({ @got.push: $_ });
    is-deeply @got, [1, 2, 3], 'migrate over a supply that is not live';
}

{
    my $supplier = Supplier.new;
    my @got;
    # A long window: this file never runs across the end of one.
    $supplier.Supply.elems(1_000_000_000).tap({ @got.push: $_ });
    $supplier.emit($_) for ^5;
    is-deeply @got, [], 'elems($seconds) reports nothing within the first window';
}
