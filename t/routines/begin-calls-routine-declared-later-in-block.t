use Test;

plan 5;

# BEGIN runs while the routine is compiled: a sub declared below does not exist.
throws-like 'sub o { sub g { h() }; BEGIN g(); sub h { 1 } }; 1', X::Comp::BeginTime,
    message => /'Undeclared routine'/;
is EVAL('sub o { sub h { 1 }; sub g { h() }; my $x = BEGIN g(); $x }; o()'), 1,
    'a sub declared above is there';

dies-ok { EVAL 'subset G of Int where BEGIN die("w"); 1' }, 'BEGIN in a subset predicate runs';

is-run 'use lib f(); sub f { "." }; say "ran"', 'use lib calls a later sub',
    :err(/'===SORRY!===' .* 'Undeclared routine:' \s+ '&'? 'f used'/), :exitcode(1);

# A block with a placeholder is not a useless variable use.
is-run '{ $^c }(1); { @^c }([1]); { $:x }(x => 1); print 1', 'no sink warning for a placeholder',
    :out<1>, :err('');

sub is-run($code, $desc, :$out = '', :$err = '', :$exitcode = 0) {
    my $p = run $*EXECUTABLE, '-e', $code, :out, :err;
    my ($o, $e) = $p.out.slurp(:close), $p.err.slurp(:close);
    ok $o ~~ $out && $e ~~ $err && $p.exitcode == $exitcode, $desc
        or diag "out: $o err: $e exit: {$p.exitcode}";
}
