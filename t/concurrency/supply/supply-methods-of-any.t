use Test;

# `Supply` methods that come from `Any` and `Mu`, `Supplier.unsanitized-supply`
# and the attributes of a `Proc::Async`.

plan 23;

my $s = Supply.from-list(1, 2, 3);

isa-ok $s.flatmap({ $_, 0 }), Supply, '.flatmap answers a Supply';
is-deeply $s.flatmap({ ($_, 0) }).list, (1, 0, 2, 0, 3, 0), '... of the flattened results';
is-deeply $s.flatmap({ Empty }).list, (), '... that may be empty';
{
    my $supplier = Supplier.new;
    my @got;
    $supplier.Supply.flatmap({ ($_, 0) }).tap({ @got.push($_) });
    $supplier.emit(1);
    $supplier.emit(2);
    is-deeply @got, [1, 0, 2, 0], '... from a live supply';
}

isa-ok $s.slice(0, 2), Seq, '.slice is a Seq';
is-deeply $s.slice(0, 2).List, (1, 3), '... of the emitted values';
isa-ok $s.values, List, '.values is a List';
is-deeply $s.values, (1, 2, 3), '... of the emitted values';

is-deeply $s.serial, True, '.serial is a Bool';
is-deeply (supply { emit 1 }).serial, True, '... for a supply block';
is-deeply Supplier.new.Supply.serial, True, '... for the Supply of a Supplier';

{
    my $supplier = Supplier.new;
    my $raw = $supplier.unsanitized-supply;
    is-deeply $raw.serial, False, 'an unsanitized supply is not serial';
    is-deeply $raw.serialize.serial, True, '... until it is serialized';
    is-deeply $raw.on-close({ ; }).serial, True, '... or wrapped';
    my @got;
    $raw.tap({ @got.push($_) });
    $supplier.emit(1);
    $supplier.emit(2);
    is-deeply @got, [1, 2], '... and it emits';
}

is-deeply Supply.from-list(1, a => 2).list, (1,), 'a named argument is no value of from-list';
is-deeply Supply.from-list(Nil, 1).list, (Any, 1), 'Nil among the values is Any';

{
    my $proc = Proc::Async.new('a', 'b', :enc<latin-1>, :!translate-nl);
    is-deeply $proc.args, ['a', 'b'], 'Proc::Async.args';
    is $proc.enc, 'latin-1', '.enc';
    is-deeply $proc.translate-nl, False, '.translate-nl';
    is Proc::Async.new('a').enc, 'utf8', 'the default of .enc';
    is-deeply Proc::Async.new('a').translate-nl, True, '... and of .translate-nl';
    is-deeply $proc.command, ('a', 'b'), '.command is still a List';
}
