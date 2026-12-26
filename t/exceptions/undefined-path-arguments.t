use v6;
use Test;

# An IO routine coerces its path to IO::Path, and refuses what cannot be one
# (#24658).

plan 7;

my $missing = $*TMPDIR.add("mutsu-no-such-file-$*PID");
throws-like { open(Any) },             Exception, 'open(Any)';
throws-like { slurp(Any) },            Exception, 'slurp(Any)';
throws-like { copy($missing, Any) },   Exception, 'copy to Any';
throws-like { mkdir(Any) },            Exception, 'mkdir(Any)';
my class NoPath { }
throws-like { open(NoPath.new) },      Exception, 'an object that has no .IO';

my class Located {
    has $.path;
    method IO { $!path.IO }
}
my $file = $*TMPDIR.add("mutsu-path-arg-$*PID");
LEAVE { $file.unlink if $file.defined }
$file.spurt('text');
is slurp(Located.new(path => $file.Str)), 'text', 'an object with an .IO of its own';
is slurp($file.Str), 'text', 'a string';
