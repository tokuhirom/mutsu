use Test;

# `dir(:test(...))` smartmatches each entry against a test that is not a
# routine: that binds no topic, so the caller's `$_` is untouched. A callable
# test sees the entry as `$_` (#18003 keeps the regex test off the topic path).

plan 4;

my $dir = $*TMPDIR.add("mutsu-dir-test-{$*PID}-{now.Num}");
$dir.mkdir;
LEAVE { .unlink for $dir.dir; $dir.rmdir }
$dir.add($_).spurt('') for <a.txt b.log c.txt>;

$_ = 'topic';
is-deeply dir($dir, :test(/ '.txt' $ /)).map(*.basename).sort.List, <a.txt c.txt>,
    'a regex test filters the entries';
is $_, 'topic', 'and leaves the caller\'s topic alone';
is-deeply dir($dir, :test({ .ends-with('.log') })).map(*.basename).List, ('b.log',),
    'a block test sees each entry as its topic';
is $_, 'topic', 'and the caller\'s topic is restored';
