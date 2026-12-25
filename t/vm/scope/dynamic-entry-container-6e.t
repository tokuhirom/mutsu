use v6.e.PREVIEW;
use Test;

# From 6.e on, `DYNAMIC::` finds an `is dynamic` variable of any caller, and
# names it as a container (#23955).

plan 9;

sub store() { DYNAMIC::<$zz> = 7 }
sub store-var() { $DYNAMIC::zz = 7 }
sub step($key) { DYNAMIC::{$key}++ }
sub bind() { my $q := DYNAMIC::<$zz>; $q = 7 }
sub raw() is raw { DYNAMIC::<$zz> }
sub between(&code) { code; 1 }

{ my $zz is dynamic = 42; store; is $zz, 7, 'DYNAMIC::<$zz> = 7' }
{ my $zz is dynamic = 42; store-var; is $zz, 7, '$DYNAMIC::zz = 7' }
{ my $zz is dynamic = 42; step '$zz'; is $zz, 43, 'DYNAMIC::{$key}++' }
{ my $zz is dynamic = 42; bind; is $zz, 7, 'my $q := DYNAMIC::<$zz>' }
{ my $zz is dynamic = 42; raw() = 6; is $zz, 6, 'from an is raw sub' }
{ my $zz is dynamic = 42; between &store; is $zz, 7, 'a caller further out' }
{ my $zz is dynamic = 42; DYNAMIC::<$zz> = 3; is $zz, 3, "the running frame's own" }
{
    my Str $zz is dynamic = "42";
    store;
    CATCH { default { isa-ok $_, X::TypeCheck, 'the declared type is checked' } }
}
{
    my $zz = 42;
    store;
    CATCH { default { like .message, /'not declared as dynamic'/, 'a variable that is not dynamic' } }
}
