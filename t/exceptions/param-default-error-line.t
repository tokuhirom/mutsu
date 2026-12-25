use v6;
use Test;

# An error or warning in a parameter's default is reported on the line of the
# signature, not on the line of the call (#24260).

plan 11;

sub line-of(&code, Str $name) {
    try code();
    $!.backtrace.list.first(*.subname eq $name).line
}

my $line = $?LINE;
sub fails(:$t = die("x")) { $t }
sub pos($t = die("y")) { $t }
sub several($a,
    $b = die("z")) {
    $b
}
multi sub cand($q = die("mm")) { $q }
class A {
    method m($x, :$y = die("m")) { $y }
    multi method n($x = die("n")) { $x }
}
sub thrower { die "inner" }
sub calls($a = thrower()) { $a }

is line-of({ fails() }, 'fails'), $line + 1, 'a named parameter';
is line-of({ pos() }, 'pos'), $line + 2, 'a positional parameter';
is line-of({ several(1) }, 'several'), $line + 3, 'a signature of several lines: its first one';
is line-of({ cand() }, 'cand'), $line + 7, 'a multi candidate';
is line-of({ A.m(1) }, 'm'), $line + 9, 'a method';
is line-of({ A.n }, 'n'), $line + 10, 'a multi method';
is line-of({ calls() }, 'thrower'), $line + 12, 'a routine the default calls has its own line';
is line-of({ calls() }, 'calls'), $line + 13, '... and its caller the line of the signature';

# A warning's text ends with "in sub NAME at FILE line N".
sub warned-at(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :err;
    $proc.err.slurp(:close) ~~ / 'in sub f at -e line ' (\d+) / ?? +$0 !! Nil
}
is warned-at(qq[\nsub f(\$a = "a" ~ Any) \{ \$a \}\n\nf();]), 2, 'a warning in a default';
is warned-at(qq[\nsub f(\$x, \$a = "a" ~ \$x) \{ \$a \}\n\nf(Any);]), 2,
    'a warning in a default made of operators';

sub after($a = 1 + 1) { die "body" }
my $call = $?LINE + 1;
try after();
is $!.backtrace.list.first(*.subname eq 'after').line, $call - 2, 'an error of the body keeps its own line';
