use v6;
use Test;

# A plain subset of the program's top level is made when the parse reaches
# it, as on rakudo, so a later BEGIN reaches it at parse time (ADR-20414,
# #20166). A trailing syntax error shows that the BEGIN ran before the parse
# finished.

plan 9;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    $proc.out.slurp(:close)
}

is run-code('subset Big of Int where * > 2; BEGIN say 3 ~~ Big, 1 ~~ Big; 1 +;'), "TrueFalse\n",
    'a BEGIN smartmatches against a subset with a where clause at parse time';
is run-code('subset S of Str; BEGIN say "x" ~~ S, 1 ~~ S; 1 +;'), "TrueFalse\n",
    'and against one without';
is run-code('subset P of Int where * > 0 and die "tail"; BEGIN say 3 ~~ P; 1 +;'), "True\n",
    'a loose tail keeps the declaration visible to a subsequent BEGIN';

subset Big of Int where * > 2;
my $t = BEGIN Big;
ok $t === Big, 'the subset a BEGIN saw is the subset the program sees';
is $t.^name, 'Big', 'it keeps its name';
ok 5 ~~ $t, 'its where clause accepts at run time';
nok 2 ~~ $t, '... and rejects';
my Big $x = 9;
is $x, 9, 'a variable typed with it takes a matching value';
throws-like { $x = 1 }, X::TypeCheck::Assignment, 'and rejects one that does not match';
