use Test;

# #22150: `try` takes a statement, so the symbols a `try require M <...>`
# imports are bindings of the scope holding the `try`, not of the `try`
# region (Bench's `(try require ::('Telemetry') <&infix:<->>) === Nil`).

plan 6;

try require ::('Telemetry') <&infix:<->>;
my $a = ::('Telemetry').new;
is (::('Telemetry').new - $a).^name, 'Telemetry::Period',
    'an operator imported by a statement try require is used after the try';

sub later { my $t = ::('Telemetry').new; (::('Telemetry').new - $t).^name }
is later(), 'Telemetry::Period', 'a routine of the same scope sees it too';

sub in-routine {
    my $r = (try require ::('Telemetry') <&infix:<->>) === Nil;
    my $t = ::('Telemetry').new;
    ($r, (::('Telemetry').new - $t).^name);
}
my ($was-nil, $name) = in-routine();
nok $was-nil, 'the try yields the module when the require succeeds';
is $name, 'Telemetry::Period', 'the import survives a try inside an expression in a routine';

my $missing = (try require ::('No::Such::Module::For::Test') <&nope>) === Nil;
ok $missing, 'a missing module is still trapped by the try';
ok $!.defined, 'and $! holds the error';
