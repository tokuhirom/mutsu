use Test;

# A `supply` block whose `whenever` over a cold source emits and then dies:
# `.tap` delivers the values emitted before the die, then runs the block's
# CLOSE phasers and reports the quit (#20888).

plan 3;

{
    my @log;
    my $conn = Supply.from-list(1, 2);
    my $s = supply { whenever $conn -> $c { emit $c; die "boom" if $c == 2 } };
    $s.tap: { @log.push("got $_") }, quit => { @log.push("quit: $_") };
    @log.push("after");
    is-deeply @log, ["got 1", "got 2", "quit: boom", "after"],
        'emits before the whenever died reach the tap before its quit';
}

{
    my @log;
    my $s = supply {
        CLOSE { @log.push("close") }
        whenever Supply.from-list(1, 2, 3) -> $c { emit $c; die "boom" if $c == 2 }
    };
    $s.tap: { @log.push("got $_") }, quit => { @log.push("quit: $_") },
        done => { @log.push("done") };
    is-deeply @log, ["got 1", "got 2", "close", "quit: boom"],
        'the block closes before the quit is reported, and no done follows';
}

{
    my @log;
    my $s = supply { emit 0; whenever Supply.from-list(1, 2) { emit $_; die "x" if $_ == 2 } };
    $s.tap: { @log.push("got $_") }, quit => { @log.push("quit: $_") };
    is-deeply @log, ["got 0", "got 1", "got 2", "quit: x"],
        'a body emit before the whenever is delivered too';
}
