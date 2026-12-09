use v6;
use Test;

# A `my subset` is made when the parse reaches it, as on rakudo, so a later
# BEGIN of its scope reaches it at parse time (ADR-20414, #20166). Its name
# stays lexical to the scope that declares it. A trailing syntax error shows
# that the BEGIN ran before the parse finished.

plan 10;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    $proc.out.slurp(:close)
}

is run-code('sub s { my subset Big of Int where * > 2; BEGIN say 3 ~~ Big }; 1 +;'), "True\n",
    'a BEGIN in a routine checks against its my subset at parse time';
is run-code('{ my subset Big of Int where * > 2; BEGIN say Big.^name }; 1 +;'), "Big\n",
    'and names it, in a block';
is run-code('my subset Big of Int where * > 2; BEGIN say 1 ~~ Big; 1 +;'), "False\n",
    'a top-level my subset';
is run-code('subset Big of Int where * > 2; { my subset Big of Str; BEGIN say "x" ~~ Big }; 1 +;'),
    "True\n", 'a nearer my subset hides an outer subset of its name';
is run-code('{ my subset Big of Int where * > 2 }; say (try EVAL "Big") // "gone"'), "gone\n",
    'its name does not leave its scope';

my $seen;
sub same { my subset Odd of Int where * % 2; BEGIN $seen = Odd; Odd }
ok $seen === same(), 'the subset a BEGIN saw is the one its scope declares';
is $seen.^name, 'Odd', '... by its name';
ok 3 ~~ $seen, 'it checks against its where';
nok 4 ~~ $seen, '... both ways';

sub never { my subset Small of Str }
subset Small of Int where * < 3;
ok 1 ~~ Small, 'a my subset of a routine that never runs does not replace a later subset';
