use Test;

# `Metamodel::Primitives.configure_destroy($type, $flag)` turns a type's
# finalization on or off (rakudo's `nqp::settypefinalize`) and returns the
# type. LMDB calls it at load time.

plan 4;

sub churn() {
    for ^4 { my @junk = (^5000).map({ [$_] }); $*VM.request-garbage-collection }
}

my $off = 0;
my $on  = 0;
class Off { method DESTROY { $off++ } }
class On  { method DESTROY { $on++ } }

is Metamodel::Primitives.configure_destroy(Off, 0).^name, 'Off', 'returns the type';
Metamodel::Primitives.configure_destroy(On, 1);

{ my @o = (^20).map({ Off.new }); my @p = (^20).map({ On.new }); }
churn();

is $off, 0, 'a type configured with 0 runs no DESTROY';
ok $on > 0, 'a type configured with 1 still runs its DESTROY';

# Turning it back on lets DESTROY run again.
Metamodel::Primitives.configure_destroy(Off, 1);
{ my @o = (^20).map({ Off.new }); }
churn();
ok $off > 0, 're-enabled finalization runs DESTROY';
