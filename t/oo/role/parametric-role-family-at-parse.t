use Test;

# A parametric role family (two `role R[...]` candidates) whose bodies run
# statements composes at parse time with each class that does it: the class
# gets the candidate its arguments select, and its methods keep that
# candidate's bodies when the unit adopts the roles. So a later BEGIN is not
# held in the prologue (#20911 slice 3). Every expectation is what rakudo
# prints.

plan 6;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    $proc.out.slurp(:close)
}

# A syntax error after the BEGIN: its output precedes the error only if it ran
# at parse time.
is run-code('my @l; role R[$x] { @l.push("one $x") }; role R[$x, $y] { @l.push("two $x $y") }; class D does R[1, 2] { }; class E does R[5] { }; BEGIN say "early {@l}"; 1 +;'),
    "early two 1 2 one 5\n",
    'the BEGIN after the classes runs at parse time';

my @log;
role R[$x] { @log.push("one $x"); method m { "one $x" } }
role R[$x, $y] { @log.push("two $x $y"); method m { "two $x $y" } }
class D does R[1, 2] { }
class E does R[5] { }
my $seen;
BEGIN $seen = @log.join(',');

is $seen, 'two 1 2,one 5', 'each class ran its own candidate body, in order';
is-deeply @log, ['two 1 2', 'one 5'], 'once each';
is D.m, 'two 1 2', 'the two-parameter class keeps its candidate method';
is E.m, 'one 5', 'the one-parameter class keeps its candidate method';
is D.new.m, 'two 1 2', 'on an instance too';
