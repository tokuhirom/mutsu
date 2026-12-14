use Test;

# #22166: an operator listed in `require M <&infix:<op>>` adds the module's
# candidates to the operator; the core candidates stay reachable.

plan 6;

try require ::('Telemetry') <&infix:<->>;
is 3 - 1, 2, 'core Int candidate after a statement try require';
is 1.5 - 1, 0.5, 'core Rat/Int candidate too';
sub f { 5 - 1 }
is f(), 4, 'a routine of the same scope keeps the core candidate';
my $t = ::('Telemetry').new;
is (::('Telemetry').new - $t).^name, 'Telemetry::Period',
    "the module's own candidate is used for its types";

{
    require Telemetry <&infix:<->>;
    is 2.5 - 1, 1.5, 'core candidate inside a block-scoped require';
    my $u = ::('Telemetry').new;
    is (::('Telemetry').new - $u).^name, 'Telemetry::Period',
        "and the module's candidate there";
}
