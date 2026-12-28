use Test;

# rakudo computes the values of an enum when the declaration is compiled, in a
# package too, and warns when a variable in the list has no value yet (#25190).

plan 17;

module Lists { my @n = <a b>; our enum E (@n); our sub enums { E.enums } }
is Lists::enums().elems, 0, 'a list variable of a module is empty when its enum is compiled';

module Filled { my @n; BEGIN @n = <c d>; our enum E (@n); our sub enums { E.enums } }
is Filled::enums().keys.sort.join(','), 'c,d', 'a BEGIN fills the list first';

module Constants { constant K = 5; our enum E (five => K, six => K + 1); our sub enums { E.enums } }
is Constants::enums()<six>, 6, 'a constant of the module is a value';

class Shifted {
    has $.x = 4;
    enum E (four => 1 +< 2, eight => 1 +< 3);
    method m { eight.value }
}
is Shifted.new.m, 8, 'an enum of a class has its computed value';
is Shifted.new.x, 4, 'and the attributes are as written';

module Outer { module Inner { our enum E (deep => 2 ** 3) }; our sub v { Inner::deep.value } }
is Outer::v(), 8, 'an enum of a nested module';

my $scalar = 5;
enum FromScalar ($scalar);
is FromScalar.enums.elems, 0, 'a scalar without a value gives none';

sub output(Str $program) {
    my $proc = run $*EXECUTABLE, '-e', $program, :out, :err;
    $proc.out.slurp(:close) ~ $proc.err.slurp(:close);
}

for (
    'my @n = <x y>; enum E (@n); say 1'             => ('@n', '; <HERE>enum E'),
    'my @n; module M { our enum E (@n) }; say 1'    => ('@n', 'our <HERE>enum E'),
    'my $n; enum E ($n); say 1'                     => ('$n', '; <HERE>enum E'),
    'my @n; my %h; enum E (|@n, |%h); say 1'        => ('%h', '; <HERE>enum E'),
) -> (:key($program), :value(($variable, $place))) {
    my $said = output($program);
    ok $said.contains("No values supplied to enum (does $variable need to be declared constant?)"),
        "worry: $program";
    ok $said.contains($place), 'at the enum';
}

for 'enum E (); say 1', 'my @n; BEGIN @n = <a b>; enum E (@n); say 1' -> $program {
    is output($program), "1\n", "no worry: $program";
}
