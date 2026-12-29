use Test;

# RUN-MAIN sinks what MAIN answers, and a program's own RUN-MAIN replaces the
# core one.

plan 14;

sub run-main(Str $code, *@args) {
    my $proc = run $*EXECUTABLE, '-e', $code, |@args, :out, :err;
    my $out = $proc.out.slurp(:close);
    my $err = $proc.err.slurp(:close);
    ($out, $err, $proc.exitcode)
}

given run-main('sub MAIN() { fail "no" }') -> ($out, $err, $code) {
    like $err, /^ 'no' $$/, 'a fail in MAIN is reported';
    is $code, 1, 'and is an unsuccessful exit';
}
given run-main('sub MAIN() { LEAVE say "left"; fail "no" }') -> ($out, $err, $code) {
    is $out, "left\n", 'also with a LEAVE';
    is $code, 1, 'the exit code';
}
given run-main('sub MAIN() { say "a"; +"abc" }') -> ($out, $err, $code) {
    like $err, /'Cannot convert string to number'/, 'a Failure as the last value';
    is $code, 1, 'the exit code';
}
is run-main('sub MAIN() { (1..3).lazy.map({ .say }) }')[0], "1\n2\n3\n", 'a lazy Seq runs';
is run-main('class S { method sink { say "sunk" } }; sub MAIN() { S.new }')[0], "sunk\n",
    'a sink method runs';
is run-main('sub MAIN() { False }')[2], 0, 'False is no failure';

is run-main('sub RUN-MAIN(&m, $r, :$in-as-argsfiles) { say &m.name, $r.raku, $in-as-argsfiles }; sub MAIN() { say "no" }')[0],
    "MAINNilTrue\n", 'an own RUN-MAIN is called instead';
like run-main('sub RUN-MAIN(&m, $r) { }; sub MAIN() { }')[1],
    /"Unexpected named argument 'in-as-argsfiles'"/, 'with the named argument';

is run-main('sub MAIN(:$v) { say $v.raku }', '--/v=1')[0], qq[IntStr.new(1, "1")\n], '--/v=1';
is run-main('sub MAIN(:$v) { say ?$v }', '--/v=ab')[0], "False\n", '--/v=ab';
like run-main('sub MAIN(Str:D :$b is required) { }')[1], /'-b=<Str>'/, 'the usage leaves out the smiley';
