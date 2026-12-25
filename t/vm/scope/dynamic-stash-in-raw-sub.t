use v6.e.PREVIEW;
use Test;

# `DYNAMIC::<$x>` as the result of an `is raw` or `is rw` sub looks the name up
# in the callers, as it does anywhere else (#23948).

plan 6;

sub raw-tail is raw { DYNAMIC::<$zz> }
sub rw-tail is rw { DYNAMIC::<$zz> }
sub raw-return is raw { return-rw DYNAMIC::<$zz> }
sub raw-key($key) is raw { DYNAMIC::{$key} }

{
    my $zz is dynamic = 42;
    is raw-tail, 42, 'the last statement of an `is raw` sub';
    is rw-tail, 42, '... of an `is rw` sub';
    is raw-return, 42, 'return-rw';
    is raw-key('$zz'), 42, 'a key known at run time';
}
{
    my $*zz = 43;
    is raw-key('$*zz'), 43, 'a dynamic variable';
}
{
    my $zz = 42;
    throws-like { raw-tail.sink }, X::Symbol::NotDynamic, 'a variable that is not dynamic';
}
