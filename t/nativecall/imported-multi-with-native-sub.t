use Test;
use lib 't/lib';
use NativeMultiFam;

# A native routine's first call rebinds its `$!do`. Imported multis stay on
# their recorded plans after that, and a native candidate still runs its
# native body.
plan 13;

sub each-warm(&call) { my @r; for ^6 { @r.push(call()) }; @r }

is each-warm({ plain-pair(3) }).join(','), ('int 3' xx 6).join(','), 'a plain family before any rebind';
is native-abs(-4), 4, 'a native sub';
is each-warm({ plain-pair(3) }).join(','), ('int 3' xx 6).join(','), 'the plain family after it';
is each-warm({ plain-pair('x') }).join(','), ('str x' xx 6).join(','), 'and its other candidate';
is each-warm({ my int32 $n = -7; nabs($n) }).join(','), (7 xx 6).join(','), 'a native candidate under a proto';
is each-warm({ nabs('x') }).join(','), ('str x' xx 6).join(','), 'the plain candidate beside it';
is each-warm({ nlen('four') }).join(','), (4 xx 6).join(','), 'a native candidate without a proto';
my @blocks = (^3).map(-> $i { -> $x { plain-pair($x) ~ nlen("a" x $i) } });
is (^12).map({ @blocks[$_ % 3]($_) }).unique.elems, 12, 'closures that call both';

# So does a role mixed into one routine.
&other does Loud;
is each-warm({ other(3) }).join(','), ('loud' xx 6).join(','), 'a role with CALL-ME takes the calls of its routine';
is each-warm({ plain-pair(3) }).join(','), ('int 3' xx 6).join(','), 'and leaves the imported multi alone';
&plain-pair does Loud;
is each-warm({ plain-pair(3) }).join(','), ('loud' xx 6).join(','), 'until it is mixed into that one';
is each-warm({ nabs('x') }).join(','), ('str x' xx 6).join(','), 'a family with a proto is left alone too';
&nabs does Loud;
is each-warm({ nabs('x') }).join(','), ('loud' xx 6).join(','), 'until it is mixed into it';
