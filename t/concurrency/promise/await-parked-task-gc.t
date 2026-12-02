use Test;

# A `start` task parked on an `await` of a promise nothing else can reach
# is garbage, and so is everything its frame holds (#19819, ADR-17790
# gate 2). A parked task whose promise is still reachable from outside must
# survive a collection and resume when the promise is kept.

plan 4;

my constant N = 100;

# DESTROY counts per group: rakudo runs DESTROY lazily, so a later phase
# must not count an earlier phase's late destructions.
my %destroyed;
my $lock = Lock.new;
class Holder {
    has $.group;
    has $.id;
    submethod DESTROY { $lock.protect: { %destroyed{$!group}++ } }
}
sub destroyed($group) { $lock.protect: { %destroyed{$group} // 0 } }

sub churn() {
    $*VM.request-garbage-collection for ^3;
    my @junk = (^200000).map({ [$_] });
    sleep 0.2;
    $*VM.request-garbage-collection;
}

# The awaited promise is reachable only from the parked frame.
for ^N -> $i {
    start { my $h = Holder.new(:group<unreachable>, id => $i); my $p = Promise.new; await $p; $h.id }
}
sleep 0.5;
churn();
ok destroyed('unreachable') > N div 2,
    'a task parked on a promise only it references is collected with its frame';

# The same, parked inside a `for` loop and inside a `try`: the promise is
# also held by the loop's and the region's resume records.
for ^N -> $i {
    start {
        my $h = Holder.new(:group<loop>, id => $i);
        for ^3 -> $k { my $p = Promise.new; await $p if $k == 1 }
        $h.id
    }
    start {
        my $h = Holder.new(:group<try>, id => $i);
        try { my $p = Promise.new; await $p }
        $h.id
    }
}
sleep 0.5;
churn();
ok destroyed('loop') > N div 2 && destroyed('try') > N div 2,
    'a task parked in a loop or a try is collected too';

# The awaited promises stay reachable from here: nothing is collected.
my @vows;
my @tasks = (^N).map: -> $i {
    my $p = Promise.new;
    @vows.push: $p.vow;
    start { my $h = Holder.new(:group<held>, id => $i); await $p; $h.id }
};
sleep 0.5;
churn();
is destroyed('held'), 0, 'a task parked on a promise still reachable elsewhere survives';

.keep(True) for @vows;
my @ids = await @tasks;
is-deeply @ids.sort.List, (^N).List, 'every surviving parked task resumes when its promise is kept';
