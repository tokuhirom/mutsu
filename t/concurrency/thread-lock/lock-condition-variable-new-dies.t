use Test;

# A condition variable comes from a lock, and what `cue` throws on the current
# thread (#23525).
plan 8;

throws-like { Lock::ConditionVariable.new }, X::Lock::ConditionVariable::New,
    message => "Cannot directly create a ConditionVariable; use the 'condition' method on a lock";
isa-ok Lock.new.condition, Lock::ConditionVariable;

my $scheduler = CurrentThreadScheduler.new;
throws-like { $scheduler.cue({ die "oops" }) }, X::AdHoc, message => 'oops',
    'an exception of the code leaves cue';
{
    my @caught;
    lives-ok { $scheduler.cue({ die "oops" }, catch => { @caught.push: .message }) },
        'a :catch takes it';
    is-deeply @caught, ['oops'], '... and is given it';
}
throws-like { $scheduler.cue({ 1 }, in => 1, at => now) }, X::AdHoc,
    message => 'Cannot specify :at and :in at the same time';
throws-like { $*SCHEDULER.cue({ 1 }, in => 1, at => now) }, X::AdHoc,
    message => 'Cannot specify :at and :in at the same time';
{
    my $n = 0;
    $scheduler.cue({ $n++ }, times => 3);
    is $n, 3, ':times runs the code that often';
}
