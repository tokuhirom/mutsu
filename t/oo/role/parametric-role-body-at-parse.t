use Test;

# A parametric role whose body reads its own parameters composes with the
# class that does it at parse time: the class's compose binds the role's
# parameters to the class's arguments and runs the body at the class's
# closing `}`, as rakudo does, so a later BEGIN is not held in the prologue
# (#20911 slice 2). Every expectation is what rakudo prints.

plan 7;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    $proc.out.slurp(:close)
}

# A syntax error after the BEGIN: its output precedes the error only if it ran
# at parse time.
for (
    'my @l; role R[$x] { @l.push($x) }; class A does R[1] { }; BEGIN say "early {@l}"; 1 +;',
        "early 1\n", 'one parameter',
    'my @l; role S[Int $n, $m] { my $s = $n + $m; @l.push($s) }; class C does S[3, 4] { }; BEGIN say "early {@l}"; 1 +;',
        "early 7\n", 'a typed parameter, two of them and a body lexical',
) -> $code, $out, $what {
    is run-code($code), $out, "$what: the BEGIN after the class runs at parse time";
}

my @log;
@log.push("start");
role R[$x] { @log.push("R $x") }
class A does R[1] { }
class B does R["two"] { }
role S[Int $n, $m] { my $sum = $n + $m; @log.push("S $sum") }
class C does S[3, 4] { }
role U[$a] { method a { $a }; @log.push("U $a") }
class E does U[42] { }
my $seen;
BEGIN $seen = @log.join(',');
role V[$q, $r = 5] { @log.push("V $q $r") }
class F does V[1] { }
@log.push("end");

is $seen, 'R 1,R two,S 7,U 42', 'each compose ran its body with its own arguments';
is-deeply @log, ['R 1', 'R two', 'S 7', 'U 42', 'V 1 5', 'start', 'end'],
    'once each, before the mainline, into the same array';
is E.a, 42, 'a method still closes over the parameter';
is E.new.a, 42, 'on an instance too';

# A defaulted parameter, which the parse-time binding leaves to the run-time
# compose: it still runs at compile time (the class below), with its default.
is @log.grep(*.starts-with('V')).join, 'V 1 5', 'a defaulted parameter takes its default';
