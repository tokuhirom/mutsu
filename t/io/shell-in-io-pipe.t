use Test;

plan 7;

# `shell($cmd, :in)` opens the child's stdin as an IO::Pipe, as `run` does
# (MongoDB::Log pipes its log lines into `shell 'sort >> MongoDB.log', :in`).
my $f = $*TMPDIR.add("mutsu-shell-in-pipe-{$*PID}.txt");
LEAVE $f.unlink if $f.e;

my Proc $p = shell "cat > '$f'", :in;
isa-ok $p.in, IO::Pipe, ':in gives an IO::Pipe';
$p.in.say('line one');
$p.in.print("line two\n");
$p.in.close;
# Wait for `cat` to finish before reading what it wrote.
is $p.exitcode, 0, 'cat exits cleanly';
is $f.slurp, "line one\nline two\n", 'what is written reaches the command';

# With :in and :out the command's output is read back.
my $q = shell 'tr a-z A-Z', :in, :out;
$q.in.print('shout');
$q.in.close;
is $q.out.slurp(:close), 'SHOUT', ':in and :out together';

# `.command` is the command string alone, as in rakudo.
is-deeply shell('true').command, ('true',), '.command holds the command string';

# :merge captures stderr into .out, as for run.
my $m = shell 'echo to-out; echo to-err >&2', :merge;
is $m.out.slurp(:close).lines.sort.List, ('to-err', 'to-out'), ':merge captures both streams';

is shell('exit 3').exitcode, 3, 'exit code is kept';
