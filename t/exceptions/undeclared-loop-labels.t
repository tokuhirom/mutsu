use Test;

# `next B` needs a label `B` in sight: any other `B` is an undeclared routine,
# which is refused before the unit runs.

plan 10;

sub refused($code, $desc) {
    my $proc = run $*EXECUTABLE, '-e', "print 'ran'; $code", :out, :err;
    my $out = $proc.out.slurp(:close);
    my $err = $proc.err.slurp(:close);
    ok ($out eq '' and $err.contains('Undeclared routine') and $err.contains('B used at line 1')),
        $desc or diag "$out\n$err";
}
refused 'for 1 { next B }',                       'next';
refused 'for 1 { last B }',                       'last';
refused 'for 1 { redo B }',                       'redo';
refused 'for 1 { next B if 0 }',                  'with a modifier';
refused '{ B: for 1, 2 { } }; for 1 { next B }',  'a label of another block';
refused 'sub f { next B }; B: for 1, 2 { f }',    'a label that comes later';

is EVAL('my @r; B: for 1, 2 { for 3, 4 { next B if $_ == 4; @r.push($_) } }; @r.join'), '33',
    'a label around the loop';
is EVAL('my $n = 0; B: while $n < 5 { $n++; last B if $n == 3 }; $n'), 3, 'a label of while';
is EVAL('my @r; B: for 1, 2 { sub f { next B }; f; @r.push(1) }; @r.elems'), 0,
    'a label around a routine';

throws-like { EVAL 'my %h = :$0;' }, X::Syntax, ':$0 names no pair',
    message => /'Malformed initializer'|'Confused'/;
