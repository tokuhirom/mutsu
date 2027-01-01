use Test;

# `Supply.interval` hands an own scheduler the numbers it was given: as Nums
# they round the scheduler's `Instant`, and the first tick of a virtual clock
# came an advance too late (Concurrent::Progress with Test::Scheduler).
plan 7;

my class Recorder does Scheduler {
    has @.cued;
    method cue(&code, *%how) { @!cued.push(%how); Cancellation.new }
    method loads { 0 }
    method uncaught_handler { }
    method handle_uncaught(|) { }
}

sub cued(|args) {
    my $*SCHEDULER = Recorder.new;
    Supply.interval(|args).tap;
    $*SCHEDULER.cued[0]
}

is-deeply cued(1), { every => 1, in => 0 }, 'an Int, and no delay';
is-deeply cued(0.5), { every => 0.5, in => 0 }, 'a Rat';
is-deeply cued(1, 1/3), { every => 1, in => 1/3 }, 'a delay';
is-deeply cued(1e0, 2), { every => 1e0, in => 2 }, 'a Num';

{
    my $scheduler = Recorder.new;
    Supply.interval(2, :$scheduler).tap;
    is-deeply $scheduler.cued[0], { every => 2, in => 0 }, 'a scheduler in :scheduler';
}
{
    my $*SCHEDULER = Recorder.new;
    (supply { whenever Supply.interval(3) { } }).tap;
    is-deeply $*SCHEDULER.cued[0], { every => 3, in => 0 }, 'in a whenever';
    my $at = now;
    is $at + $*SCHEDULER.cued[0]<in>, $at, 'the first tick is due at once';
}
