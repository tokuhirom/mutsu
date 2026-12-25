use Test;

# A supply block runs one handler at a time: what a handler sends to a
# `whenever` of its own block waits until the handler has returned (#23406).

plan 16;

sub log-of(&code) {
    my @log;
    code(@log);
    @log.join(' ');
}

is log-of(-> @log {
    my $p = Supplier.new;
    my $q = Supplier.new;
    my $s = supply {
        whenever $p.Supply { @log.push: 'a'; $q.emit(1); @log.push: 'b' }
        whenever $q.Supply { @log.push: 'q' }
    }
    $s.tap;
    $p.emit(1);
}), 'a b q', 'an emit to a sibling whenever waits for the body';

is log-of(-> @log {
    my $p = Supplier.new;
    my $s = supply { whenever $p.Supply { @log.push: "a$_"; $p.emit($_ - 1) if $_; @log.push: "b$_" } }
    $s.tap;
    $p.emit(2);
}), 'a2 b2 a1 b1 a0 b0', 'an emit to the running whenever itself';

is log-of(-> @log {
    my $p = Supplier.new;
    my $s = supply { whenever $p.Supply { @log.push: "a$_"; emit $_; @log.push: "b$_" } }
    $s.tap({ @log.push: "t$_"; $p.emit($_ - 1) if $_; @log.push: "u$_" });
    $p.emit(2);
}), 'a2 t2 u2 b2 a1 t1 u1 b1 a0 t0 u0 b0', 'an emit by the tap of the block';

is log-of(-> @log {
    my $p = Supplier.new;
    my $s = supply { whenever $p.Supply { @log.push: 'a'; $p.done; @log.push: 'b'; LAST @log.push: 'L' } }
    $s.tap({;}, done => { @log.push: 'done' });
    $p.emit(2);
}), 'a b L done', 'the end of the source waits';

is log-of(-> @log {
    my $p = Supplier.new;
    my $s = supply { whenever $p.Supply { @log.push: 'a'; $p.quit('x'); @log.push: 'b'; QUIT { default { @log.push: 'Q' } } } }
    $s.tap({;}, done => { @log.push: 'done' });
    $p.emit(2);
}), 'a b Q done', 'the quit of the source waits, and QUIT handles it';

is log-of(-> @log {
    my $p = Supplier.new;
    my $s = supply { whenever $p.Supply { @log.push: 'a'; $p.quit('x'); @log.push: 'b' } }
    $s.tap({;}, quit => { @log.push: "quit:{ .message }" });
    $p.emit(2);
}), 'a b quit:x', 'the quit of the source waits, and reaches the tap';

is log-of(-> @log {
    my $p = Supplier.new;
    my $s = supply { whenever $p.Supply { @log.push: 'a'; whenever Supply.from-list(7, 8) { @log.push: "n$_"; emit $_ }; @log.push: 'b' } }
    $s.tap({ @log.push: "x$_" }, done => { @log.push: 'done' });
    $p.emit(1);
    $p.done;
}), 'a b n7 x7 n8 x8 done', 'a nested whenever over a cold supply runs after the body';

is log-of(-> @log {
    my $p = Supplier.new;
    my $s = supply {
        whenever $p.Supply {
            @log.push: 'a';
            whenever Supply.from-list(1, 2) {
                @log.push: "n$_";
                whenever Supply.from-list(5, 6) { @log.push: "m$_" }
                @log.push: 'o';
            }
            @log.push: 'b';
        }
    }
    $s.tap;
    $p.emit(2);
}), 'a b n1 o n2 o m5 m6 m5 m6', 'two levels of nested whenevers, in the order of the events';

is log-of(-> @log {
    my $p = Supplier.new;
    my $s = supply { whenever $p.Supply { @log.push: 'a'; whenever Supply.from-list(1, 2) { @log.push: "n$_" }; die 'x' } }
    $s.tap({;}, quit => { @log.push: 'quit' });
    $p.emit(2);
}), 'a quit', 'nothing that waits runs once the body has died';

is log-of(-> @log {
    my $p = Supplier.new;
    my $s = supply { whenever $p.Supply { @log.push: 'a'; whenever Supply.from-list(1, 2) { @log.push: "n$_" }; done } }
    $s.tap({;}, done => { @log.push: 'done' });
    $p.emit(2);
}), 'a done', 'nothing that waits runs once the body ran `done`';

is log-of(-> @log {
    my $p = Supplier.new;
    my $s = supply { whenever $p.Supply { @log.push: 'a'; whenever Supply.from-list(1, 2) { @log.push: "n$_"; done }; @log.push: 'z' } }
    $s.tap({;}, done => { @log.push: 'done' });
    $p.emit(2);
    $p.emit(3);
}), 'a z n1 done', '`done` in a waiting body ends the block';

is log-of(-> @log {
    my $p = Supplier.new;
    my $s = supply { whenever $p.Supply { @log.push: 'a'; whenever Supply.from-list(1, 2) { @log.push: "n$_" }; next; @log.push: 'z' } }
    $s.tap;
    $p.emit(2);
    $p.emit(3);
}), 'a n1 n2 a n1 n2', '`next` ends the body, and what waits runs';

is log-of(-> @log {
    my $p = Supplier.new;
    my $s = supply { whenever $p.Supply { LAST { whenever Supply.from-list(1, 2) { @log.push: "n$_" }; @log.push: 'z' } } }
    $s.tap({;}, done => { @log.push: 'done' });
    $p.emit(2);
    $p.done;
}), 'z n1 n2 done', 'a whenever in a LAST phaser runs after the phaser';

is log-of(-> @log {
    my $p = Supplier.new;
    my $q = Supplier.new;
    my $s = supply { whenever $p.Supply { LAST { whenever $q.Supply { @log.push: "q$_"; emit $_ } } } }
    $s.tap({ @log.push: "x$_" }, done => { @log.push: 'done' });
    $p.done;
    $q.emit(1);
    $q.done;
}), 'q1 x1 done', 'a live whenever in a LAST phaser keeps the block open';

is log-of(-> @log {
    my $q = Supplier.new;
    my $s = supply {
        whenever $q.Supply { @log.push: "q$_" }
        whenever Supply.from-list(1, 2) { @log.push: "a$_"; $q.emit($_); @log.push: "b$_" }
    }
    $s.tap;
}), 'a1 b1 a2 b2 q1 q2', 'an emit to a sibling while the sources are opened';

is log-of(-> @log {
    my $q = Supplier.new;
    my $s = supply {
        whenever $q.Supply { @log.push: "q$_"; done if $_ == 2 }
        whenever Supply.from-list(1, 2, 3) { @log.push: "a$_"; $q.emit($_) }
    }
    $s.tap({ ; }, done => { @log.push: 'done' });
}), 'a1 a2 a3 q1 q2 done', '... which can end the block';
