use Test;

# The error for Perl's `do BLOCK while` points behind the condition.

plan 12;

sub marked(Str $code) {
    my $file = $*TMPDIR.add("obsolete-do-{$*PID}-{$++}.raku");
    LEAVE $file.unlink;
    $file.spurt($code);
    my $proc = run $*EXECUTABLE, $file, :out, :err;
    $proc.out.slurp(:close);
    my $err = $proc.err.slurp(:close);
    ($err ~~ /'Unsupported use of ' (do '...' \w+)/ ?? "$0: " !! '')
        ~ $err.lines.first(/'------>'/).subst(/^ '------> '/, '');
}

is marked('do { 1 } while 0;'), 'do...while: do { 1 } while 0<HERE>;', 'before a semicolon';
is marked('do { 1 } while 0 ; say 2'), 'do...while: do { 1 } while 0<HERE> ; say 2', 'before a blank and a semicolon';
is marked('my $i; do { $i++ } until $i > 3; say $i'),
    'do...until: my $i; do { $i++ } until $i > 3<HERE>; say $i', 'until';
is marked('do { 1 } for 1..2; say 2'), 'do...for: do { 1 } for 1..2<HERE>; say 2', 'for';
is marked('if 1 { do { 1 } while 0 }'), 'do...while: if 1 { do { 1 } while 0 <HERE>}', 'before the end of a block';
is marked("do \{ 1 } while 0\n"), 'do...while: <BOL><HERE><EOL>', 'at the end of the file';
is marked('do { 1 } while ;'), 'do { 1 } while<HERE> ;', 'a missing condition comes first';

is marked('my $r = (do { 1 } while 0); say 2'),
    'do...while: my $r = (do { 1 } while 0<HERE>); say 2', 'in parentheses';
is marked('say [do { 1 } for 1..2]'), 'do...for: say [do { 1 } for 1..2<HERE>]', 'in brackets';
is marked('my @a = 1, 2; say @a[do { 0 } for 1]'),
    'do...for: my @a = 1, 2; say @a[do { 0 } for 1<HERE>]', 'in a subscript';
is (1, do { 2 } for 1, 2).raku, '((1, 2), (1, 2))', 'not behind a comma';
is ((do { 3 }) for 1, 2).raku, '(3, 3)', 'nor for a block in parentheses of its own';
