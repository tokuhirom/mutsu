use v6;
use Test;

# A `my enum` whose values are literal integers or strings is made at parse
# time, numbered as its run-time declaration numbers it, so a later BEGIN of
# its scope reaches its type and values, as on rakudo (ADR-20414, #20166). A
# trailing syntax error shows that the BEGIN ran before the parse finished.

plan 9;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    $proc.out.slurp(:close)
}

is run-code('sub f { my enum E (a => 3, b => 7, "c"); BEGIN say c.value }; 1 +;'), "8\n",
    'integer values, and one counted on from them';
is run-code('sub f { my enum F (x => "s", "y"); BEGIN say F.enums }; 1 +;'),
    "Map.new((x => s, y => t))\n", 'string values, and one incremented from them';
is run-code('{ my enum G (:p(5), :q(9)); BEGIN say q.value }; 1 +;'), "9\n",
    'colon pairs, in a block';
is run-code('my enum H (a => 2, "b"); BEGIN say b.value; 1 +;'), "3\n",
    'at the top level';

my $begin;
sub values-of { my enum K (a => 10, "b", c => 20); BEGIN $begin = K.enums.values.sort.join(","); b }
is $begin, '10,11,20', 'the values the BEGIN saw';
is values-of().value, 11, 'the run declares the same values';
is values-of().^name, 'K', '... of the same enum';

my enum L (u => 'x', 'v');
is v.value, 'y', 'a string value counts on at run time too';
my enum M (n => 4, 'o');
is o.value, 5, 'so does an integer one';
