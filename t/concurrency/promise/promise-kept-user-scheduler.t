use Test;

# `.then`, `.andthen` and `.orelse` of a promise that is resolved already start
# their block through the promise's scheduler, as those of a planned one do. So
# do `Promise.Supply` and a `whenever` on the promise.

plan 23;

# Runs what it was cued with when it is told to.
my class ManualScheduler {
    has @.cues;
    has @.how;
    method cue(&code, *%how) {
        @!how.push: %how.keys.sort.join(',');
        @!cues.push: &code;
        class { method cancel() { } }.new
    }
    method uncaught_handler() { Nil }
    method handle_uncaught($exception) { note $exception }
    method loads() { @!cues.elems }
    method run() {
        my $n = 0;
        while @!cues { @!cues.shift.(); $n++ }
        $n
    }
}

sub resolved($scheduler, :$kept, :$broken) {
    my $promise = Promise.new(:$scheduler);
    $broken.defined ?? $promise.break($broken) !! $promise.keep($kept);
    $promise
}

{
    my $scheduler = ManualScheduler.new;
    my $ran = 0;
    my $then = resolved($scheduler, kept => 1).then({ $ran++; .result + 1 });
    is-deeply $scheduler.how, ['catch'], 'then on a kept promise cues its scheduler';
    is $ran, 0, 'and does not run the block itself';
    is $then.status, Planned, 'so its promise is planned';
    is $scheduler.run, 1, 'the scheduler has one thing to run';
    is $then.status, Kept, 'which keeps the promise';
    is $then.result, 2, 'with what the block returns';
}

{
    my $scheduler = ManualScheduler.new;
    my $then = resolved($scheduler, broken => 'no').then({ .cause.message });
    is $then.status, Planned, 'then on a broken promise is cued too';
    $scheduler.run;
    is $then.result, 'no', 'and sees the cause';
}

{
    my $scheduler = ManualScheduler.new;
    my $and = resolved($scheduler, kept => 1).andthen({ 'and' });
    my $or = resolved($scheduler, broken => 'no').orelse({ 'or' });
    is-deeply ($and.status, $or.status), (Planned, Planned), 'andthen and orelse are cued';
    is $scheduler.run, 2, 'once each';
    is-deeply ($and.result, $or.result), ('and', 'or'), 'and run';
}

{
    my $scheduler = ManualScheduler.new;
    my $and = resolved($scheduler, broken => 'no').andthen({ 'and' });
    my $or = resolved($scheduler, kept => 1).orelse({ 'or' });
    is-deeply ($and.status, $or.status), (Broken, Kept), 'an outcome passed on needs no block';
    is $scheduler.cues.elems, 0, 'and no cue';
}

{
    my $scheduler = ManualScheduler.new;
    my @got;
    resolved($scheduler, kept => 7).Supply.tap({ @got.push: $_ });
    is-deeply @got, [], 'Promise.Supply waits for the scheduler';
    $scheduler.run;
    is-deeply @got, [7], 'which delivers the result';
}

{
    my $scheduler = ManualScheduler.new;
    my @got;
    supply {
        whenever resolved($scheduler, kept => 1) { emit $_ }
        whenever resolved($scheduler, kept => 2) { emit $_ }
    }.tap({ @got.push: $_ }, done => { @got.push: 'done' });
    is-deeply @got, [], 'a whenever on a kept promise waits for the scheduler';
    # In another order than they were cued in.
    $scheduler.cues.pop.();
    is-deeply @got, [2], 'which may run them in any order';
    $scheduler.run;
    is-deeply @got, [2, 1, 'done'], 'and the block is done after the last one';
}

{
    my $scheduler = ManualScheduler.new;
    my @got;
    supply { whenever resolved($scheduler, kept => 1) { emit $_ } }.tap({ @got.push: $_ }).close;
    $scheduler.run;
    is-deeply @got, [], 'a tap closed before the scheduler runs gets nothing';
}

{
    my $scheduler = class { method cue(|) { die 'no cue' } }.new;
    throws-like { resolved($scheduler, kept => 1).then({ 1 }) }, X::AdHoc, message => 'no cue',
        'a cue that dies is what then dies of';
    my @got;
    my $supply = supply { whenever resolved($scheduler, kept => 1) { emit $_ } };
    $supply.tap({ @got.push: $_ }, quit => { @got.push: .message });
    is-deeply @got, ['no cue'], 'and what a supply block quits with';
    throws-like { react { whenever resolved($scheduler, kept => 1) { done } } }, X::AdHoc,
        message => 'no cue', 'and what a react dies of';
    throws-like { await supply { whenever resolved($scheduler, kept => 1) { done } } }, X::AdHoc,
        message => 'no cue', 'and an awaited supply block';
}

# vim: expandtab shiftwidth=4
