use v6;
use Test;

# A call whose arguments do not bind dies inside the routine it called, on
# the first call of a site and on every later one (#23843).

class C {
    method type($a, Int $b = 1) { 'body' }
    submethod sub-m(Int $x) { }
    method named(:$x!) { }
    method none() { }
}
sub typed(Int $x) { }
sub checked($a where * > 0) { }
sub one($a) { }
sub none() { }

my $c = C.new;
my $str = 'x';
my $name = 'type';
my (&v-typed, &v-checked, &v-one, &v-none) = &typed, &checked, &one, &none;

my @shapes =
    'a class method'          => ('type',    { C.type(1, $str) }),
    'an instance method'      => ('type',    { $c.type(1, $str) }),
    'a method by name'        => ('type',    { $c."$name"(1, $str) }),
    'a submethod'             => ('sub-m',   { $c.sub-m($str) }),
    'too few for a method'    => ('type',    { $c.type() }),
    'too many for a method'   => ('none',    { $c.none(1) }),
    'a missing named'         => ('named',   { $c.named() }),
    'a sub'                   => ('typed',   { typed($str) }),
    'a sub in a variable'     => ('typed',   { v-typed($str) }),
    'a where in a variable'   => ('checked', { v-checked(-1) }),
    'too few in a variable'   => ('one',     { v-one() }),
    'too many in a variable'  => ('none',    { v-none(1) }),
;

plan 2 * @shapes;

# The routines between the call and here, without rakudo's own frames.
sub frames(&code) {
    try code();
    $!.backtrace.list.map(*.subname).grep(* ∉ ('', 'throw', 'throw_or_die'))
        .toggle(* ne 'frames').join(' ')
}

for @shapes -> (:key($what), :value(($routine, &code))) {
    my @seen = (^3).map: { frames(&code) };
    is @seen[0], $routine, "$what: the first call";
    is @seen[1..2].unique.join('|'), $routine, "$what: later calls";
}
