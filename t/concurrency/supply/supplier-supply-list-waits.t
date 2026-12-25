use Test;

# `.list` / `.Seq` / `.iterator` of a `Supplier`'s supply answer at once and
# read each value when it is asked for; they do not wait for the supply to end.

plan 16;

for list => { .list }, Seq => { .Seq }, List => { .List } -> (:key($name), :value(&how)) {
    my $s = Supplier.new;
    my $l = how($s.Supply);
    $s.emit(1);
    $s.emit(2);
    is $l[0], 1, ".$name: a value is there as soon as it is emitted";
    $s.emit(3);
    $s.done;
    is $l.join(','), '1,2,3', ".$name: all the values once the supply is done";
}

{
    my $s = Supplier.new;
    my $i = $s.Supply.iterator;
    $s.emit(1);
    is $i.pull-one, 1, '.iterator pulls a value';
    $s.emit(2);
    is $i.pull-one, 2, 'and one emitted after that pull';
    $s.done;
    ok $i.pull-one =:= IterationEnd, 'and ends with the supply';
}

{
    my $s = Supplier.new;
    my @l := $s.Supply.list;
    $s.emit(7);
    is @l[0], 7, 'a bound @ variable does not read the list to its end';
}

{
    my $s = Supplier.new;
    my $l = $s.Supply.list;
    $s.emit(1);
    $s.quit("broken");
    is $l[0], 1, 'the value before a quit';
    throws-like { $l[1].so }, X::AdHoc, 'the quit is thrown where the list reaches it', message => 'broken';
}

{
    my $s = Supplier.new;
    my $emitter = start { sleep .1; $s.emit($_) for 1..3; $s.done };
    is-deeply $s.Supply.Array, [1, 2, 3], '.Array waits for the end';
    await $emitter;
}

{
    my $c = Channel.new;
    my $i = $c.list.iterator;
    my @l := $c.list;
    $c.send($_) for 1, 2;
    is $i.pull-one, 1, 'the iterator of a channel list pulls a value';
    is @l[0], 2, 'a bound channel list reads one value';
}

is Supply.from-list(1, 2).iterator.pull-one, 1, '.iterator of a static supply';
