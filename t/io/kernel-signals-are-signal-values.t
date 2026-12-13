use v6;
use Test;

# `$*KERNEL.signals` holds the `Signal` enum values indexed by number, with
# `Any` where no signal has the number (#21867).

plan 5;

my @s = $*KERNEL.signals;
ok @s[0] === Any, 'slot 0 is Any';
ok @s[2] === Signal::SIGINT, 'SIGINT sits at its number';
is @s[2].Int, 2, 'and numifies to it';
ok @s.grep(Signal).elems > 10, 'the other slots are Signal values';
ok so(@s.first(* === Signal::SIGTERM)), 'SIGTERM is among them';
