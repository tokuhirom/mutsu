use v6;
use Test;

# A `my enum` is made when the parse reaches it, as on rakudo, so a later
# BEGIN of its scope reaches its type and values at parse time (ADR-20414,
# #20166). Its names stay lexical to the scope that declares them. A trailing
# syntax error shows that the BEGIN ran before the parse finished.

plan 12;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    $proc.out.slurp(:close)
}

is run-code('sub f { my enum E <a b>; BEGIN say b.value }; 1 +;'), "1\n",
    'a BEGIN in a routine reads a value of its my enum at parse time';
is run-code('{ my enum E <a b>; BEGIN say E.enums }; 1 +;'), "Map.new((a => 0, b => 1))\n",
    'and the enum type, in a block';
is run-code('my enum E <a b>; BEGIN say b ~~ E; 1 +;'), "True\n",
    'a top-level my enum, whose value smartmatches its type';
is run-code('{ my enum E <a b>; { BEGIN say a.key } }; 1 +;'), "a\n",
    'a BEGIN in a scope inside the enum\'s';
is run-code('{ my enum E <a b>; { my constant b = 7; BEGIN say b } }; 1 +;'), "7\n",
    'a constant of a nearer scope hides a value of the name';
is run-code('{ my enum E <a b> }; say (try EVAL "b") // "gone"'), "gone\n",
    'the enum\'s names do not leave its scope';

my $value;
sub enums { my enum E <x y z>; BEGIN $value = y; y }
is $value.value, 1, 'the BEGIN saw the value';
ok $value === enums(), 'the value a BEGIN saw is the value the routine sees';
is $value.WHICH, enums().WHICH, '... with the same identity';
is $value.^name, 'E', 'its type is the enum';

# A later BEGIN of the unit is not held back by the enum: it runs at parse
# time too, before the program does.
my @log;
sub g { my enum F <p q>; BEGIN @log.push(q.key) }
BEGIN @log.push('later');
is @log.join(','), 'q,later', 'BEGINs after the enum run at parse time, in order';

my $outer;
{ my enum G <m n>; { my enum G <n o>; BEGIN $outer = n.value } }
is $outer, 0, 'a nearer my enum of the same value name wins';
