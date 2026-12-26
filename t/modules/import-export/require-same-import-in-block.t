use v6;
use Test;

# Loading a file that itself uses a module the program uses leaves the
# program's own imports in place (#24344).

plan 5;

my $dir = $*TMPDIR.add("require-same-import-{$*PID}-{now.Int}");
$dir.mkdir;
LEAVE { .unlink for $dir.dir; $dir.rmdir }
my $file = $dir.add('Hook.rakumod');
$file.spurt: 'use Test; sub helper is export { 7 }; class Hook { method run { helper() } }';

sub load { require "$file"; ::('Hook').new.run }

is load(), 7, 'the file runs with its own import';
is load(), 7, '... again';
my $program = $dir.add('program.raku');
$program.spurt: qq:to/END/;
    use Test;
    sub load \{ require "{$file}"; }
    load; load;
    ok 1, 'after';
    diag 'note';
    done-testing;
    END
my $run = run $*EXECUTABLE, $program, :out, :err;
is $run.out.slurp(:close).lines.join('|'), 'ok 1 - after|1..1', 'a program calls its imports afterwards';
like $run.err.slurp(:close), /note/, '... all of them';
is $run.exitcode, 0, '... and ends well';
