use v6;
use Test;

plan 4;

# A proto's `where` that dies raises its error once: the fast dispatch path
# hands it to the caller instead of matching again on the interpreter path,
# which ran the `where` a second time and made a CATCH around the call
# handle the error twice (#22964).
proto sub guarded(Int:D $x where { $x < 10 or die "too big" }) {*}
multi sub guarded(Int:D $x) { $x * 2 }

my $caught = 0;
{
    guarded(30);
    CATCH { default { $caught++ } }
}
is $caught, 1, 'a CATCH around the call handles the error once';

throws-like { guarded(30) }, X::AdHoc, message => 'too big',
    'throws-like runs its checks once';

is guarded(3), 6, 'a passing where still dispatches';

my $msg;
try { guarded(11); CATCH { default { $msg = .message } } }
is $msg, 'too big', 'the error is the where clause\'s';
