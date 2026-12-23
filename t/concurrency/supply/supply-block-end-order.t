use v6;
use Test;

plan 18;

# What runs, and in which order, when a `supply` block or one of its
# `whenever`s ends (#23406).

my @log;
my ($p, $q);

sub source($name, $supplier) { $supplier.Supply.on-close({ @log.push: "closed-$name" }) }

sub trace(&make, &feed) {
    @log = ();
    $p = Supplier.new;
    $q = Supplier.new;
    my $tap = make().tap({ @log.push: "x$_" },
        done => { @log.push: 'done' },
        quit => { @log.push: 'quit' });
    feed($tap);
    @log.join(' ')
}

sub one() {
    supply {
        whenever source('p', $p) {
            emit $_;
            last if $_ == 2;
            done if $_ == 3;
            die 'x' if $_ == 4;
            LAST { @log.push: 'LAST' }
        }
        CLOSE { @log.push: 'CLOSE' }
    }
}

is trace(&one, { $p.emit(1); $p.done }), 'x1 LAST closed-p done CLOSE', 'the source is done';
is trace(&one, { $p.emit(2); $p.emit(1) }), 'x2 closed-p LAST CLOSE done', 'last in the body';
is trace(&one, { $p.emit(3); $p.emit(1) }), 'x3 closed-p CLOSE done', 'done in the body';
is trace(&one, { $p.emit(4); $p.emit(1) }), 'x4 closed-p CLOSE quit', 'die in the body';
is trace(&one, { $p.emit(1); $^t.close; $p.emit(1); $p.done }), 'x1 closed-p CLOSE',
    'the tap is closed: neither LAST nor done runs later';

sub two() {
    supply {
        whenever source('p', $p) {
            emit $_;
            last if $_ == 2;
            LAST { @log.push: 'LAST-p' }
            QUIT { default { @log.push: 'QUIT-p' } }
        }
        whenever source('q', $q) { emit "q$_"; LAST { @log.push: 'LAST-q' } }
        CLOSE { @log.push: 'CLOSE' }
    }
}

is trace(&two, { $p.emit(1); $p.done; $q.emit(1); $q.done }),
    'x1 LAST-p closed-p xq1 LAST-q closed-q done CLOSE', 'each source closes with its whenever';
is trace(&two, { $p.emit(2); $q.emit(1); $q.done }),
    'x2 closed-p LAST-p xq1 LAST-q closed-q done CLOSE', 'last in one of two';
is trace(&two, { $p.emit(2); $q.emit(1); $^t.close }),
    'x2 closed-p LAST-p xq1 closed-q CLOSE', 'last in one, then the tap is closed';
is trace(&two, { $p.quit('z'); $q.emit(1); $q.done }),
    'QUIT-p closed-p xq1 LAST-q closed-q done CLOSE', 'a handled quit runs no LAST';

sub unhandled() {
    supply {
        whenever source('p', $p) { emit $_; LAST { @log.push: 'LAST-p' } }
        whenever source('q', $q) { emit $_ }
        CLOSE { @log.push: 'CLOSE' }
    }
}
is trace(&unhandled, { $p.quit('z'); $q.emit(1); $q.done }), 'quit closed-q CLOSE',
    'a source that quits ends the block and closes the other source';

sub block-dies() {
    supply {
        CLOSE { @log.push: 'CLOSE' }
        whenever source('p', $p) { emit $_ }
        emit 1;
        die 'e';
    }
}
is trace(&block-dies, { ; }), 'x1 closed-p CLOSE quit', 'the block itself dies';

sub chained() {
    my $inner = supply {
        whenever source('p', $p) { emit $_ }
        CLOSE { @log.push: 'inner-CLOSE' }
    }
    supply {
        whenever $inner.on-close({ @log.push: 'closed-inner' }) {
            emit $_;
            die 'u' if $_ == 3;
            LAST { @log.push: 'LAST' }
        }
        CLOSE { @log.push: 'CLOSE' }
    }
}
is trace(&chained, { $p.emit(1); $p.done }),
    'x1 closed-p LAST closed-inner inner-CLOSE done CLOSE', 'a block over a block: done';
like trace(&chained, { $p.emit(3); $p.emit(1) }), /^ x3 .* 'inner-CLOSE CLOSE quit' $/,
    'a block over a block: die closes the inner one first';

sub nested() {
    supply {
        whenever source('p', $p) {
            whenever source('q', $q) { emit $_; last if $_ == 2; LAST { @log.push: 'LAST-q' } }
            LAST { @log.push: 'LAST-p' }
        }
        CLOSE { @log.push: 'CLOSE' }
    }
}
is trace(&nested, { $p.emit(1); $q.emit(1); $q.done; $p.done }),
    'x1 LAST-q closed-q LAST-p closed-p done CLOSE', 'a nested whenever: done';
is trace(&nested, { $p.emit(1); $q.emit(2); $p.done }),
    'x2 closed-q LAST-q LAST-p closed-p done CLOSE', 'a nested whenever: last';

sub plain() { source('p', $p) }
is trace(&plain, { $^t.close; $p.done }), 'closed-p', 'no done after a plain tap is closed';
is trace(&plain, { $^t.close; $p.quit('z') }), 'closed-p', 'no quit after a plain tap is closed';
{
    my $s = Supplier.new;
    my @seen;
    my $a = $s.Supply.tap({ ; }, done => { @seen.push: 'a' });
    $s.Supply.tap({ ; }, done => { @seen.push: 'b' });
    $a.close;
    $s.done;
    is @seen.join(' '), 'b', 'the other tap still sees done';
}
