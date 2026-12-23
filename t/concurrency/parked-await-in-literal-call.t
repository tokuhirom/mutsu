use Test;

# A closure called with a value, or whose parameter is typed, ran in a light
# frame that could not be parked: each waiting task held a thread.

plan 4;

sub threads() { '/proc/self/task'.IO.d ?? '/proc/self/task'.IO.dir.elems !! 0 }

sub parked(&body) {
    my $starter = Promise.new;
    my (@ready, @worker);
    my &waiter = -> $id { await $starter; $id };
    for ^100 -> $id {
        @ready.push: my $ready = Promise.new;
        @worker.push: start { $ready.keep; body(&waiter, $id) };
    }
    await @ready;
    sleep 0.2;
    my $threads = threads();
    $starter.keep(1);
    $threads, (await @worker).sum
}

my ($threads, $sum) = parked -> &waiter, $id { my &w = -> $i { waiter(3) }; w($id) };
cmp-ok $threads, '<', 60, 'a call with a literal argument parks';
is $sum, 300, '... and answers';

($threads, $sum) = parked -> &waiter, $id { my &w = -> Int $i { waiter($i) + 0 }; w($id) };
cmp-ok $threads, '<', 60, 'a closure with a typed parameter parks';
is $sum, 4950, '... and answers';
