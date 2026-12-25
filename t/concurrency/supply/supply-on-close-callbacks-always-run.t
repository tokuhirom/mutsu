use Test;

# The `.on-close` callbacks of a source run however the block that listens to
# it ends (#23980), and a `react` whose body dies does not wait for its sources.

plan 18;

sub log-of(&code) {
    my @log;
    code(@log);
    @log.join(' ')
}

is log-of(-> @log {
    my $p = Supplier.new;
    try react {
        whenever $p.Supply.on-close({ @log.push: 'closed' }) { die 3 }
        $p.emit(1);
    }
}), 'closed', 'react: a whenever that dies';

is log-of(-> @log {
    my $p = Supplier.new;
    try react {
        whenever $p.Supply.on-close({ @log.push: 'closed' }) { }
        whenever Supply.from-list(1) { die 3 }
    }
}), 'closed', 'react: a sibling that dies';

is log-of(-> @log {
    my $p = Supplier.new;
    react {
        whenever $p.Supply.on-close({ @log.push: 'closed' }) { }
        whenever Supply.from-list(1) { done }
    }
}), 'closed', 'react: a sibling that runs `done`';

is log-of(-> @log {
    my $p = Supplier.new;
    try react {
        whenever $p.Supply.on-close({ @log.push: 'closed' }) { }
        die 3;
    }
    @log.push: $!.message;
}), 'closed 3', 'react: a body that dies after its whenever';

throws-like {
    my $p = Supplier.new;
    react {
        whenever $p.Supply { }
        die 'body';
    }
}, X::React::Died, message => 'body', '... which is reported as X::React::Died';

is log-of(-> @log {
    my $p = Supplier.new;
    react {
        whenever $p.Supply.on-close({ @log.push: 'closed' }) { }
        done;
    }
}), 'closed', 'react: a body that runs `done` after its whenever';

is log-of(-> @log {
    my $p = Supplier.new;
    sub f {
        react {
            whenever $p.Supply.on-close({ @log.push: 'closed' }) { }
            return 7;
        }
    }
    @log.push: f;
}), '7', 'react: a body that returns from its routine closes nothing';

is log-of(-> @log {
    my $p = Supplier.new;
    for 1, 2 {
        react {
            whenever $p.Supply.on-close({ @log.push: 'closed' }) { }
            last;
        }
        @log.push: $_;
    }
}), 'closed 1 closed 2', 'react: `last` in the body ends the react, not a loop around it';

like log-of(-> @log {
    try react {
        whenever Supply.from-list(1, 2).on-close({ @log.push: 'closed' }) { die 3 }
    }
}), /^ closed/, 'react: a cold source, a body that dies';

like log-of(-> @log {
    react {
        whenever Supply.from-list(1, 2).on-close({ @log.push: 'closed' }) { @log.push: $_; done }
    }
}), /^ '1 closed'/, 'react: a cold source, a body that runs `done`';

is log-of(-> @log {
    my $p = Supplier.new;
    my $s = supply {
        whenever $p.Supply.on-close({ @log.push: 'closed' }) { emit $_ }
    }
    $s.tap({ @log.push: "x$_" }, quit => { @log.push: 'quit' });
    $p.emit(1);
    $p.quit('e');
}), 'x1 quit closed', 'supply: the only source quits';

is log-of(-> @log {
    my $p = Supplier.new;
    my $s = supply {
        whenever $p.Supply.on-close({ @log.push: 'closed' }) { emit $_ }
        1;
    }
    $s.tap({ @log.push: "x$_" }, quit => { @log.push: 'quit' });
    $p.emit(1);
    $p.quit('e');
}), 'x1 quit', 'supply: a source that quits has no tap to close in any other block';

is log-of(-> @log {
    my $p = Supplier.new;
    my $q = Supplier.new;
    my $s = supply {
        whenever $p.Supply.on-close({ @log.push: 'p' }) { emit $_ }
        whenever $q.Supply.on-close({ @log.push: 'q' }) { emit $_ }
    }
    $s.tap({ @log.push: "x$_" }, quit => { @log.push: 'quit' });
    $q.quit('e');
}), 'quit p', '... but its sibling is closed';

is log-of(-> @log {
    my $p = Supplier.new;
    my $s = supply {
        whenever $p.Supply.on-close({ @log.push: 'closed' }) {
            emit $_;
            last;
            LAST @log.push: 'LAST';
        }
    }
    $s.tap({ @log.push: "x$_" }, done => { @log.push: 'done' });
    $p.emit(1);
}), 'x1 LAST closed done', 'supply: `last` in the only whenever';

is log-of(-> @log {
    my $p = Supplier.new;
    my $s = supply {
        whenever $p.Supply.on-close({ @log.push: 'closed' }) {
            emit $_;
            last;
            LAST @log.push: 'LAST';
        }
        1;
    }
    $s.tap({ @log.push: "x$_" }, done => { @log.push: 'done' });
    $p.emit(1);
}), 'x1 closed LAST done', 'supply: `last` in any other block';

is log-of(-> @log {
    my $p = Supplier.new;
    my $s = supply {
        whenever $p.Supply.on-close({ @log.push: 'closed' }) { die 3 }
    }
    $s.tap({ @log.push: "x$_" }, quit => { @log.push: 'quit' });
    $p.emit(1);
}), 'closed quit', 'supply: a whenever that dies';

is log-of(-> @log {
    my $p = Supplier.new;
    my $s = supply {
        whenever $p.Supply.on-close({ @log.push: 'closed' }) { emit $_ }
    }
    my $t = $s.tap({ @log.push: "x$_" });
    $p.emit(1);
    $t.close;
}), 'x1 closed', 'supply: the tap is closed';

is log-of(-> @log {
    my $p = Supplier.new;
    react {
        whenever $p.Supply.on-close({ @log.push: 'closed' }) { done }
        $p.emit(1);
    }
    $p.emit(2);
}), 'closed', 'react: once, not again for a later event';
