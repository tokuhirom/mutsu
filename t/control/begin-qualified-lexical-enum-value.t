use v6;
use Test;

# A parse-time BEGIN reaches a value of a `my enum` the parse made by its
# qualified name (`G::q`) as well as by its short one (#20778, ADR-20414).
# A trailing syntax error shows that the BEGIN ran before the parse finished.

plan 5;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    $proc.out.slurp(:close)
}

is run-code('my enum G <p q>; BEGIN say G::q.value; 1 +;'), "1\n",
    'a top-level my enum value by its qualified name';
is run-code('sub f { my enum H <x y>; BEGIN say H::y.value }; 1 +;'), "1\n",
    'one of a routine';
is run-code('{ my enum K <a b>; { BEGIN say K::b.key } }; 1 +;'), "b\n",
    'one of a scope around the BEGIN';

my $value;
sub enums { my enum E <x y z>; BEGIN $value = E::z; E::z }
ok $value === enums(), 'the value a BEGIN saw is the value the routine sees';
is $value.^name, 'E', 'its type is the enum';
