use Test;

# #18667: a `Thread.start` thread nothing calls `.finish` on used to stay
# unjoined until the process ended (and was never joined when it ended with
# `exit`), keeping its stack mapped. mutsu now joins a finished thread at the
# next `Thread.start`. That must stay invisible: a later `.finish` on such a
# thread still answers True, as rakudo's does.

plan 4;

my $lock = Lock.new;
my $done = 0;
my @threads = (^40).map: { Thread.start({ $lock.protect({ $done++ }) }) };

# Wait for every body to return.
my $deadline = now + 60;
sleep 0.01 while $lock.protect({ $done }) < 40 && now < $deadline;
is $lock.protect({ $done }), 40, 'all 40 fire-and-forget threads ran';
sleep 0.2;

# This start joins the finished ones behind the program's back.
my $trigger = Thread.start({ 1 });

my @answers = @threads.map(*.finish);
is @answers.grep(*.so).elems, 40, '.finish on an already-reaped thread still answers True';
is @threads.map(*.finish).grep(*.so).elems, 40, '... and so does a second .finish';

$trigger.finish;
# Many more short threads than one process could keep unjoined comfortably.
for ^200 { Thread.start({ 1 }) }
pass 'starting 200 more threads that nobody finishes is fine';
