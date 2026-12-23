use Test;

# A value still in its element's container coerces into an enum (#23380).
plan 3;

enum E (:A("cur row"), :G<group>);
sub f(Map (E(Str) :$e = E::A)) { $e }
sub g(*%a) { f(%a) }
is g(:e<group>), G, 'a slurpy hash, unpacked';
is g(), A, 'the default';
sub h([E(Str) $e]) { $e }
my @a = "group",;
my $r := @a[0];
is h(@a), G, 'an array element that is bound elsewhere';
