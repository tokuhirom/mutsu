use v6;
use Test;

# `.Supply` of a list that nothing has read yet is read by its tap (#24307),
# and the exceptions of an on-demand producer end where Rakudo's do.

plan 30;

{
    my $n = 0;
    my $s = (1..4).map({ $n++; $_ }).Supply;
    is $n, 0, '.Supply does not run the callback of a .map';
    my @seen;
    $s.tap({ @seen.push("$_:$n") });
    is @seen.join(' '), '1:1 2:2 3:3 4:4', 'the tap runs it an element at a time';
    @seen = ();
    $s.tap({ @seen.push("$_:$n") });
    is @seen.join(' '), '1:4 2:4 3:4 4:4', 'a second tap reads the same elements';
}
{
    my $n = 0;
    my $s = Supply.from-list(gather { for 1..4 { $n++; .take } });
    is $n, 0, 'Supply.from-list does not run a gather';
    my @seen;
    $s.tap({ @seen.push("$_:$n") });
    is @seen.join(' '), '1:1 2:2 3:3 4:4', 'the tap runs it';
}
{
    my $n = 0;
    my $done = False;
    (1..4).map({ $n++; $_ }).Supply.tap({ last if $_ == 2 }, done => { $done = True });
    is $n, 2, 'a last in the tap ends the source';
    ok $done, 'and the supply is done';
    my @seen;
    (1..*).map({ $_ }).Supply.tap({ @seen.push($_); done if $_ == 3 });
    is-deeply @seen, [1, 2, 3], 'an endless source ends with a done';
}
{
    my $reason;
    my @seen;
    (1..3).map({ die "boom" if $_ == 2; $_ }).Supply
        .tap({ @seen.push($_) }, quit => { $reason = .message });
    is-deeply @seen, [1], 'the elements before the exception are emitted';
    is $reason, 'boom', 'the exception is the quit of the supply';
    throws-like { (1..3).map({ die "boom" if $_ == 2; $_ }).Supply.tap }, X::AdHoc,
        message => 'boom', 'it leaves a tap without a quit handler';
}
{
    is (await (1..5).map({ $_ }).Supply), 5, 'await';
    my $s = (1..5).map({ $_ }).Supply;
    is (await $s), 5, 'await of a supply in a variable';
    my $m = (1..5).Supply.map(* + 1);
    is (await $m), 6, 'await of a derived supply';
}

# An on-demand producer that dies.
sub dying { Supply.on-demand(-> $s { $s.emit(1); die "x" }) }
throws-like { dying.tap({ ; }) }, X::AdHoc, message => 'x', 'no quit handler';
throws-like { dying.map(* + 1).tap({ ; }) }, X::AdHoc, message => 'x',
    'no quit handler behind a .map';
throws-like { dying.tap({ ; }, quit => { die "y" }) }, X::AdHoc, message => 'y',
    'what the quit handler throws leaves the tap';
lives-ok { Supply.on-demand(-> $s { $s.emit(1); $s.quit("x") }).tap({ ; }) },
    'a quit of the producer itself is not thrown';
lives-ok { Supply.on-demand(-> $s { $s.done; die "x" }).tap({ ; }) },
    'nor is an exception after its done';
lives-ok { Supply.on-demand(-> $s { $s.emit(1) }).tap({ die "x" }, quit => { die "y" }) },
    'nor what a quit handler throws for an exception of the tap';
{
    my @seen;
    lives-ok {
        Supply.on-demand(-> $s { $s.emit($_) for 1..3 }).tap({ @seen.push($_); last if $_ == 2 })
    }, 'a last in the tap of a producer';
    is-deeply @seen, [1, 2], 'ends it';
}

# A block merged with a list, and a `.head` of an interval in a block.
{
    my $block = supply { emit 1; emit 2 };
    is $block.merge((5..6).Supply).list.sort.join(' '), '1 2 5 6',
        '.merge keeps the values of a supply block';
    my @seen;
    react { whenever $block.merge((5..6).Supply) { @seen.push($_) } }
    is @seen.sort.join(' '), '1 2 5 6', 'in a react too';
}
{
    my $s = supply { whenever Supply.interval(0.01).head(3) { emit "i$_" } };
    is $s.list.join(' '), 'i0 i1 i2', '.list of a block over a headed interval';
    is (await $s), 'i2', 'await of it';
    is $s.merge((5..6).Supply).list.sort.join(' '), '5 6 i0 i1 i2', '.merge of it';
}
{
    is (await supply { whenever Supply.interval(0.01).head(2) { emit $_; LAST { emit 'last' } } }),
        'last', 'await runs the LAST phaser when .head ends the source';
    my $c = Channel.new;
    $c.send(1);
    $c.close;
    is (await supply { whenever $c.Supply { emit $_; LAST { emit 5 } } }), 5,
        'and when the source is done';
    my $dies = Supply.on-demand(-> $e { $e.emit(1); die 'x' });
    is (await supply { whenever $dies { emit $_; QUIT { default { emit 42 } } } }), 42,
        'await ends after a QUIT phaser took the quit of the source';
}
