use Test;

# A tap that was given no `quit` handler throws the reason: the exception
# leaves the `quit` or `emit` call that caused it (#23920).

plan 38;

{
    my $s = Supplier.new;
    my @got;
    $s.Supply.tap({ @got.push: $_ });
    $s.emit(1);
    throws-like { $s.quit("boo") }, X::AdHoc, 'quit throws under a tap without a handler', message => 'boo';
    lives-ok { $s.quit("again") }, 'the second quit has no tap left to throw for';
    is @got, [1], 'the values before it arrived';
}

{
    my class X::Mine is Exception { method message { 'mine' } }
    my $s = Supplier.new;
    $s.Supply.act({ ; });
    throws-like { $s.quit(X::Mine.new) }, X::Mine, 'act: the exception is the one given';
}

{
    my $s = Supplier.new;
    $s.Supply.tap;
    throws-like { $s.quit("bare") }, X::AdHoc, 'a tap without any callback', message => 'bare';
}

{
    my $s = Supplier.new;
    $s.Supply.tap(done => { flunk 'done runs' });
    throws-like { $s.quit("d") }, X::AdHoc, 'a tap with only a done callback', message => 'd';
}

{
    my $s = Supplier.new;
    my $tap = $s.Supply.tap({ ; });
    $tap.close;
    lives-ok { $s.quit("boo") }, 'a closed tap does not throw';
}

{
    my $s = Supplier.new;
    my @q;
    $s.Supply.tap({ ; }, quit => { @q.push: .message });
    lives-ok { $s.quit("boo") }, 'a tap with a handler does not throw';
    is @q, ['boo'], 'its handler ran';
}

{
    my $s = Supplier.new;
    my @q;
    $s.Supply.tap({ ; }, quit => { @q.push: 'first' });
    $s.Supply.tap({ ; });
    $s.Supply.tap({ ; }, quit => { @q.push: 'third' });
    dies-ok { $s.quit("boo") }, 'one tap of several without a handler throws';
    is @q, ['first'], 'the taps after it are not told';
}

for
    map   => { .map({ die 'x' }) },
    grep  => { .grep({ die 'x' }) },
    do    => { .do({ die 'x' }) },
    block => -> $src { supply { whenever $src { die 'x' } } }
-> (:key($name), :value(&derive)) {
    my $s = Supplier.new;
    derive($s.Supply).tap({ ; });
    throws-like { $s.emit(1) }, X::AdHoc, "$name: a stage that dies throws at the emit", message => 'x';
}

for
    map    => { .map({ $_ }) },
    unique => { .unique },
    tail   => { .tail(1) },
    share  => { .share },
    block  => -> $src { supply { whenever $src { emit $_ } } }
-> (:key($name), :value(&derive)) {
    my $s = Supplier.new;
    derive($s.Supply).tap({ ; });
    throws-like { $s.quit("far") }, X::AdHoc, "$name: a quit goes through the stage", message => 'far';
}

{
    my @seen;
    throws-like {
        (supply { emit 1; die 'x' }).map({ $_ }).tap({ @seen.push: $_ })
    }, X::AdHoc, 'an on-demand source that dies throws at the tap', message => 'x';
    is @seen, [1], 'after its values';
}

{
    my $s = Supplier.new;
    my @log;
    (supply { CLOSE @log.push('closed'); whenever $s.Supply { die 'x' } }).tap({ ; });
    try $s.emit(1);
    @log.push: $!.message;
    is @log, ['closed', 'x'], 'the block is closed before the exception leaves';
}

{
    my $s = Supplier::Preserving.new;
    $s.emit(1);
    $s.quit("kept");
    my @got;
    throws-like { $s.Supply.tap({ @got.push: $_ }) }, X::AdHoc, 'a preserved quit throws at the tap', message => 'kept';
    is @got, [1], 'after the preserved values';
}

{
    my $s = Supplier.new;
    my @log;
    (supply { whenever $s.Supply { emit $_; QUIT { default { @log.push: 'phaser' } } } }).tap({ ; });
    lives-ok { $s.quit("boo") }, 'a QUIT phaser that handles it leaves nothing to throw';
}

# What a stage's callable throws is the stage's to hear: a CATCH around the
# `emit` runs only for the exception that leaves it.
for
    map     => { .map({ die 'x' }) },
    grep    => { .grep({ die 'x' }) },
    do      => { .do({ die 'x' }) },
    first   => { .first({ die 'x' }) },
    unique  => { .unique(as => { die 'x' }) },
    squish  => { .squish(as => { die 'x' }) },
    reduce  => { .reduce(-> $, $ { die "x" }) },
    produce => { .produce(-> $, $ { die "x" }) },
    min     => { .min({ die 'x' }) },
    sort    => { .sort({ die 'x' }) }
-> (:key($name), :value(&derive)) {
    my $s = Supplier.new;
    my @log;
    derive($s.Supply).tap({ ; }, quit => { @log.push: "quit {.message}" });
    {
        $s.emit(1);
        $s.emit(2);
        $s.done;
        CATCH { default { @log.push: 'CATCH' } }
    }
    is @log, ['quit x'], "$name: a handled quit runs no CATCH around the emit";
}

{
    my @log;
    {
        Supply.from-list(1, 2).unique(as => { die 'x' }).tap({ ; }, quit => { @log.push: "quit {.message}" });
        CATCH { default { @log.push: 'CATCH' } }
    }
    is @log, ['quit x'], 'unique over a static supply quits too';
}

{
    my $s = Supplier.new;
    my @log;
    $s.Supply.map({ die 'x' }).tap({ ; });
    {
        $s.emit(1);
        CATCH { default { @log.push: 'CATCH' } }
    }
    is @log, ['CATCH'], 'an unhandled quit runs it once';
}
