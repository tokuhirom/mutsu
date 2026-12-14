use lib 't/lib';
use Test;

# A role written with an EXPORTHOW::DECLARE declarator composes when its
# declaration closes, as rakudo composes it: its HOW's `compose` runs then,
# once, and a later BEGIN sees the composed role (#20911).

use ComposeLogHow;

plan 7;

my @at-mainline = @ComposeLogHow::LOG;

logrole R[$x] { method v { $x } }
class C does R[5] { }

my ($composed-before-begin, $role-name);
BEGIN {
    $composed-before-begin = +@ComposeLogHow::LOG;
    $role-name = R.^name;
}

is @at-mainline.elems, 1, 'the compose ran at parse time, before the mainline';
is +@ComposeLogHow::LOG, 1, 'the run time does not compose the role again';
is $composed-before-begin, 1, 'a later BEGIN runs after the compose';
is $role-name, 'R', 'a later BEGIN reaches the role';
is C.new.v, 5, 'a class composes the role';

# Nothing is kept in the BEGIN-time prologue, which `MUTSU_TRACE=begin`
# would name.
my $code = q:to/CODE/;
    use ComposeLogHow;
    logrole R[$x] { method v { $x } }
    my $s;
    BEGIN $s = +@ComposeLogHow::LOG;
    say $s;
    CODE
my $proc = run $*EXECUTABLE, '-It/lib', '-e', $code, :out, :err,
    :env(%*ENV, MUTSU_TRACE => 'begin');
is $proc.out.slurp(:close), "1\n", 'the BEGIN ran after the compose';
nok $proc.err.slurp(:close).contains('kept in the prologue'), 'no BEGIN is reported kept';
