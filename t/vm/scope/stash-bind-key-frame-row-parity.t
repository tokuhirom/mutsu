use Test;

# ADR-21132 D1: `Stash.BIND-KEY` is a frame row. From the VM it shares the
# container of the variable its value was read from; every other entry runs
# the frame-free fallback, which binds the value. `ASSIGN-KEY` and
# `package_at_key` read no frame.

plan 10;

package P { }

my $x = 1;
P::.BIND-KEY('$bound', $x);
$x = 2;
is $P::bound, 2, 'BIND-KEY with a variable shares its container';

P::<$colon> := $x;
$x = 3;
is $P::colon, 3, ':= on a stash key shares the container';

P::.ASSIGN-KEY('$assigned', $x);
$x = 4;
is $P::assigned, 3, 'ASSIGN-KEY stores the value';

P::.BIND-KEY('$literal', 10);
is $P::literal, 10, 'BIND-KEY with a literal binds the value';

my $assign = 'ASSIGN-KEY';
P::."$assign"('$quoted', 30);
is $P::quoted, 30, 'a quoted method name reaches the ASSIGN-KEY row';

my $bind = 'BIND-KEY';
P::."$bind"('$quoted-bind', 31);
is $P::quoted-bind, 31, 'a quoted method name reaches the BIND-KEY row';

P::.^find_method('BIND-KEY')(P::, '$found', 40);
is $P::found, 40, '.^find_method reaches the BIND-KEY fallback';

is P::.package_at_key('Q').^name, 'P::Q', 'package_at_key mints a package';

sub caller-bind { CALLER::.BIND-KEY('$w', 5) }
my $w = 0;
caller-bind();
is $w, 5, 'BIND-KEY on CALLER:: binds in the caller';

sub caller-colon { CALLER::<$v> := 99 }
my $v = 1;
caller-colon();
is $v, 99, ':= on CALLER:: binds in the caller';
