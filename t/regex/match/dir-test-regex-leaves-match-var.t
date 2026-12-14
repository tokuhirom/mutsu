use Test;

# `dir(:test($regex))` asks `$regex.ACCEPTS($name)` per entry. rakudo binds
# that match's `$/` in `dir`'s own frame, so the caller's `$/` and `$0` keep
# the caller's last match. A regex that runs no user code is only asked
# whether each entry matches (#18003).

plan 12;

my $dir = $*TMPDIR.add("mutsu-dir-rx-{$*PID}-{now.Num}");
$dir.mkdir;
LEAVE { .unlink for $dir.dir; $dir.rmdir }
$dir.add($_).spurt('') for <libfoo.so.7 LIBBAR.so.8 notes.txt>;

sub names(\seq) { seq.map(*.basename).sort.List }

'abc' ~~ /(b)/;
is-deeply names(dir($dir, :test(/ 'lib' \w+ '.so.' (\d+) $ /))), ('libfoo.so.7',),
    'a regex with a capture filters the entries';
is ~$/, 'b', 'the caller\'s $/ is untouched';
is ~$0, 'b', 'and so is $0';

is-deeply names(dir($dir, :test(/:i 'lib' /))), <LIBBAR.so.8 libfoo.so.7>,
    'an inline :i modifier applies';
is-deeply names(dir($dir, :test(rx:i/ LIB /))), <LIBBAR.so.8 libfoo.so.7>,
    'an rx:i adverb applies';
is ~$/, 'b', 'the caller\'s $/ is still untouched';

my $rx = rx/:i '.so.' (\d+) $/;
is-deeply names(dir($dir.Str, :test($rx))), <LIBBAR.so.8 libfoo.so.7>,
    'a regex in a variable, over a Str path';
is ~$/, 'b', 'leaves the caller\'s $/ too';

my @dirs = sort dir($dir, :test($rx));
@dirs[*-1].basename ~~ $rx;
is ~$0, '7', 'a later explicit match still binds $/ (the Readline idiom)';

my @seen;
is-deeply names(dir($dir, :test(/ 'notes' { @seen.push: 1 } /))), ('notes.txt',),
    'a regex with a code block still filters';
ok @seen >= 1, 'and runs its code block';

$_ = 'topic';
dir($dir, :test(/ 'lib' /)).eager;
is $_, 'topic', 'the caller\'s topic is untouched';
