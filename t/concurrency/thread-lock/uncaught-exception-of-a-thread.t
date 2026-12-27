use v6;
use Test;

# An exception nothing catches in a Thread ends the program.

plan 5;

sub ran($code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    my $out = $proc.out.slurp(:close);
    my $err = $proc.err.slurp(:close);
    ($out, $err, $proc.exitcode)
}

my ($out, $err, $code) = ran('my $t = Thread.start({ die "oops" }); $t.finish; sleep 5; say "after"');
is $out, '', 'nothing after it runs';
like $err, /oops/, 'the message is printed';
is $code, 1, 'status 1';

($out, $err, $code) = ran('my $t = Thread.start({ try die "oops"; say "in" }); $t.finish; say "after"');
is $out, "in\nafter\n", 'a caught one does not matter';
is $code, 0, 'status 0';
