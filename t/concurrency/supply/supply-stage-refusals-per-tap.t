use Test;

# An error of a Supply's stage quits the tap; building the chain never dies (#24976).

plan 9;

sub tapped(Supply $s) {
    my @l;
    $s.tap({ @l.push($_) }, done => { @l.push('done') }, quit => { @l.push("quit " ~ .^name) });
    @l.join(' ')
}

subtest 'a stage over a dying stage quits the tap' => {
    plan 14;
    for 'batch', { .batch(:elems(2)) }, 'rotor', { .rotor(2) }, 'elems', { .elems },
        'words', { .words }, 'min', { .min }, 'tail', { .tail(2) }, 'unique', { .unique }
        -> $name, &stage {
        my $s;
        lives-ok { $s = stage(Supply.from-list(1).map({ die 'x' })) }, "$name is built";
        is tapped($s), 'quit X::AdHoc', "$name quits";
    }
}

subtest 'stages over a supply block' => {
    plan 7;
    my $s = supply { emit $_ for ^5 };
    is $s.batch(:elems(2)).list.raku, '((0, 1), (2, 3), (4,))', 'batch';
    is $s.rotor(2, :partial).list.raku, '([0, 1], [2, 3], [4])', 'rotor';
    is $s.elems.list.raku, '(1, 2, 3, 4, 5)', 'elems';
    is $s.elems.wait, 5, 'elems.wait';
    nok $s.elems.live, 'not live';
    is (supply { emit 'a b'; emit ' c' }).words.list.raku, '("a", "b", "c")', 'words';
    my @l;
    react { whenever $s.batch(:elems(3)) { @l.push(.elems) } }
    is @l.join(','), '3,2', 'in a react block';
}

subtest 'a Failure from a callback quits' => {
    plan 6;
    my $f = { Failure.new('x') };
    like tapped((supply { emit 1 }).map($f)), /^ 'quit X::AdHoc'/, 'map';
    like tapped((supply { emit 1 }).grep($f)), /^ 'quit X::AdHoc'/, 'grep';
    is tapped((supply { emit 1 }).do($f)), 'quit X::AdHoc', 'do';
    my $s = Supplier.new;
    my @l;
    $s.Supply.grep(* > 1).tap({ @l.push($_) }, quit => { @l.push(.^name) });
    $s.emit('a');
    is @l.join(','), 'X::Str::Numeric', 'grep over a live supply';
    throws-like { Supply.from-list(1, 2).grep($f).list.eager }, X::AdHoc, 'grep read as a list';
    throws-like { Supply.from-list(1, 2).do($f).list.eager }, X::AdHoc, 'do read as a list';
}

subtest 'flatmap' => {
    plan 2;
    is Supply.from-list(1, 2).flatmap({ $_, 9 }).list.raku, '(1, 9, 2, 9)', 'finite';
    my $s = Supplier.new;
    my @l;
    $s.Supply.flatmap({ $_, 1 }).tap({ @l.push($_) });
    $s.emit('a');
    is @l.raku, '["a", 1]', 'live';
}

subtest 'encode and decode' => {
    plan 5;
    is (supply { emit 'ab'.encode; emit 'é'.encode }).decode.list.join, 'abé', 'decode';
    is (supply { emit 'ab'; emit 'c' }).encode.list.map(*.list).raku, '((97, 98), (99,)).Seq', 'encode';
    my $s = Supplier.new;
    my @l;
    $s.Supply.encode.tap({ @l.push(.list) });
    $s.emit('a');
    is @l.raku, '[(97,),]', 'encode over a live supply';
    is tapped(Supply.from-list(1).decode), 'quit X::Method::NotFound', 'decode of a number';
    lives-ok { Supply.from-list(1).decode.batch(:elems(2)) }, 'only the tap finds out';
}

subtest 'minmax over values of several types' => {
    plan 1;
    my $s = Supplier.new;
    my @l;
    $s.Supply.minmax.tap({ @l.push(.raku) });
    $s.emit(1); $s.emit('5'); $s.done;
    is @l.elems, 2, 'two ranges';
}

subtest 'toggle takes the named arguments it does not know' => {
    plan 3;
    is (5, 3, 0, 4).toggle(* > 1).List, (5, 3), 'plain';
    is (5, 3, 0, 4).toggle(* > 1, :nosuch).List, (5, 3), 'an unknown name';
    is (5, 3, 0, 4).toggle(:nosuch, * > 1).List, (5, 3), 'in front of the condition';
}

subtest 'class methods of Promise refuse a promise' => {
    plan 7;
    my $p = Promise.kept(1);
    throws-like { $p.in(0) }, X::Parameter::InvalidConcreteness, 'in';
    throws-like { $p.at(now) }, X::Parameter::InvalidConcreteness, 'at';
    throws-like { $p.start({ 1 }) }, X::Parameter::InvalidConcreteness, 'start';
    throws-like { $p.anyof($p) }, X::Parameter::InvalidConcreteness, 'anyof';
    throws-like { $p.allof($p) }, X::Parameter::InvalidConcreteness, 'allof';
    is Promise.start({ 3 }).result, 3, 'start on the class';
    like $p.Str, /^ 'Promise<' \d+ '>' $/, 'Str carries an id';
}

subtest 'Channel.elems is a Failure' => {
    plan 2;
    my $r = Channel.new.elems;
    isa-ok $r, Failure;
    is $r.exception.message, 'Cannot determine number of elements on a Channel', 'message';
}
