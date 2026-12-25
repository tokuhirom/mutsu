use Test;

# An error an operator or a built-in method raises in a routine that runs as
# native code keeps its frame in the backtrace and can be resumed after, as in
# the interpreter (#23921). MUTSU_JIT_THRESHOLD=1 compiles at the first call.

plan 6;

my %env = |%*ENV, MUTSU_JIT_THRESHOLD => '1';

sub result-of(Str $code) {
    my $p = run $*EXECUTABLE, '-e', $code, :out, :err, :%env;
    my $out = $p.out.slurp(:close);
    ($out ~ $p.err.slurp(:close)).trim-trailing
}

is result-of(q:to/E/), 'caught q-done caught q-done', '.resume continues the routine';
    my @log;
    my $name = 'freddy';
    CATCH { @log.push: 'caught'; .resume }
    sub q() { $name.substr-rw(7, 1) = 'x'; @log.push: 'q-done' }
    q(); q();
    print @log.join(' ');
    E

is result-of(q:to/E/), 'caught q-done caught q-done', '.resume after a refused assignment';
    my @log;
    CATCH { @log.push: 'caught'; .resume }
    sub q($x) { my Int $y; $y = $x; @log.push: 'q-done' }
    q('a'); q('b');
    print @log.join(' ');
    E

is result-of(q[sub g { my $x = "a"; $x.zork }; g]).lines.tail(2).join("\n"),
    "  in sub g at -e line 1\n  in block <unit> at -e line 1", 'the frame of a missing method';
is result-of(q[sub g($x) { my $i = 5 % $x; $i.Int; 1 }; g(0)]).lines.tail(2).join("\n"),
    "  in sub g at -e line 1\n  in block <unit> at -e line 1", 'the frame of an exploding Failure';
is result-of(q[sub ff { fail "f" }; my $x = ff(); sub g { $x.sink }; g()]),
    "f\n  in sub ff at -e line 1\n  in block <unit> at -e line 1\n\nActually thrown at:\n  in sub g at -e line 1\n  in block <unit> at -e line 1",
    'a Failure shows both places';

is result-of(q:to/E/), 'no truth no truth', 'an error of a Bool method in a condition';
    class Boom { method Bool { die 'no truth' } }
    sub g($x) { if $x { 1 } else { 2 } }
    sub h($x) { $x || 3 }
    print (try g(Boom.new)) // $!.message, ' ', (try h(Boom.new)) // $!.message;
    E
