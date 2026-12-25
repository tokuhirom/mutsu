use Test;

# A user scheduler receives a promise's body as an ordinary callable and
# decides when to run it.

plan 8;

class Queue does Scheduler {
    has @.queue;
    method loads { 0 }
    method cue(&code, *%) { @!queue.push: &code; Nil }
}
class Now does Scheduler {
    method loads { 0 }
    method cue(&code, :&catch, *%) {
        code();
        CATCH { default { catch($_) } }
    }
}

{
    my $*SCHEDULER = Queue.new;
    my $p = Promise.start({ 42 });
    is $p.status, Planned, 'nothing ran yet';
    is $*SCHEDULER.queue.elems, 1, 'one callable was cued';
    $*SCHEDULER.queue.shift.();
    is $p.status, Kept, 'running it keeps the promise';
    is $p.result, 42, 'with the value of the block';
}
{
    my $*SCHEDULER = Now.new;
    my $broken = start { die "x" };
    is $broken.status, Broken, 'a dying body breaks the promise';
    is $broken.cause.message, "x", 'with its exception';
    my $kept = start { 5 };
    is $kept.result, 5, 'start uses $*SCHEDULER';
    is $kept.then({ .result + 1 }).result, 6, 'and so does .then';
}
