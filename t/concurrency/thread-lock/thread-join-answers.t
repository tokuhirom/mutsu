use Test;

# `Thread.join` answers the thread, and the texts of a bad unlock (#24311).

plan 4;

my $thread = Thread.start({ 5 });
ok $thread.join === $thread, 'join';
$thread = Thread.start({ 5 });
ok $thread.finish === $thread, 'finish';
throws-like { Lock.new.unlock }, Exception,
    message => 'Attempt to unlock mutex by thread not holding it', 'Lock';
throws-like { Lock::Async.new.unlock }, X::Lock::Async::NotLocked,
    message => 'Cannot unlock a Lock::Async that is not currently locked', 'Lock::Async';
