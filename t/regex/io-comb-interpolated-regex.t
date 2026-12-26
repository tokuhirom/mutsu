use v6;
use Test;

# #24491: `.comb` of a file takes a regex that interpolates a variable, as
# `Str.comb` does.

plan 4;

my $file = $*TMPDIR.add("mutsu-io-comb-{$*PID}-{now.Num}");
$file.spurt: "abcabc\n";
LEAVE $file.unlink;

my $q = 'b';
is-deeply $file.comb(rx/$q/).List, <b b>, 'IO::Path.comb';
is-deeply $file.comb(rx/$q ./, 1).List, ('bc',), 'with a limit';
given $file.open {
    is-deeply .comb(rx/$q/).List, <b b>, 'IO::Handle.comb';
    .close;
}
is-deeply $file.comb(3).List, ('abc', 'abc', "\n"), 'a size';
