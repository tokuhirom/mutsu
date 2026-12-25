use v6.e.PREVIEW;
use Test;

# From 6.e on, `DYNAMIC::<$x> := v` binds the `is dynamic` variable that the
# dynamic scope finds.

plan 7;

sub bind-value { DYNAMIC::<$zz> := 7 }
sub bind-variable { my $v = 1; DYNAMIC::<$zz> := $v; $v = 2 }
sub bind-key($k) { DYNAMIC::{$k} := 8 }
{ my $zz is dynamic = 42; bind-value; is $zz, 7, 'DYNAMIC::<$zz> := value' }
{ my $zz is dynamic = 42; bind-variable; is $zz, 2, 'DYNAMIC::<$zz> := $variable shares its container' }
{ my $zz is dynamic = 42; bind-key '$zz'; is $zz, 8, 'DYNAMIC::{$key} := value' }
{
    my $zz = 42;
    throws-like { bind-value }, X::Symbol::NotDynamic, 'a variable that is not dynamic is refused';
    is $zz, 42, '... and keeps its value';
}
throws-like { bind-key '$nowhere' }, X::NoSuchSymbol, 'a name no frame has';
{ my $*dyn = 1; bind-key '$*dyn'; is $*dyn, 8, 'a $*x by a run-time key' }
