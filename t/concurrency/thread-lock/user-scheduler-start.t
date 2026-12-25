use Test;

# `start` and `Promise` under a class that does Scheduler.
# Each row is a program and everything it prints, the errors included.

my @rows =
    ｢class S does Scheduler { method cue(&c, *%o) { say %o.keys.sort; c(); Nil }; method loads { 0 } }; my $*SCHEDULER = S.new; my $p = start { 42 }; say $p.status; say $p.result｣
        => ｢(catch)
Kept
42
｣,
    ｢class S does Scheduler { method cue(&c, *%o) { say %o.keys.sort; c(); CATCH { default { say "died: ", .message } }; Nil }; method loads { 0 } }; my $*SCHEDULER = S.new; my $p = start { die "x" }; say $p.status｣
        => ｢(catch)
died: x
Planned
｣,
    ｢class S does Scheduler { method cue(&c, :&catch) { c(); CATCH { default { catch($_) } }; Nil }; method loads { 0 } }; my $*SCHEDULER = S.new; my $p = start { die "x" }; say $p.status; say $p.cause.message｣
        => ｢Broken
x
｣,
    ｢class S does Scheduler { method cue(&c, :&catch) { say &catch.arity, &catch.count, &catch.^name; Nil }; method loads { 0 } }; my $*SCHEDULER = S.new; my $p = start { die "x" }; say $p.status｣
        => ｢11Block
Planned
｣,
    ｢class S does Scheduler { method cue(&c, :&catch) { c(); CATCH { default { catch($_) } }; Nil }; method loads { 0 } }; my $p = Promise.start({ die "x" }, :scheduler(S.new), :catch({ say "caught ", .message })); say $p.status｣
        => ｢caught x
Broken
｣,
    ｢class S does Scheduler { method cue(&c, *%o) { }; method loads { 0 } }; say S.new.uncaught_handler; my $s = S.new; $s.uncaught_handler = { say "u ", .message }; $s.handle_uncaught(X::AdHoc.new(payload => "q")); say S.^does(Scheduler); say S ~~ Scheduler｣
        => ｢(Callable)
u q
True
True
｣,
    ｢role R does Scheduler { }; say R.^name｣
        => ｢R
｣,
    ｢class S does Scheduler { method cue(&c, *%o) { say %o.keys.sort; c(); Nil }; method loads { 0 } }; my $*SCHEDULER = S.new; my $p = Promise.in(1); say $p.status｣
        => ｢(in)
Kept
｣,
;

plan +@rows;

for @rows {
    my $proc = run $*EXECUTABLE, '-e', .key, :merge;
    is $proc.out.slurp(:close), .value, .key;
}
