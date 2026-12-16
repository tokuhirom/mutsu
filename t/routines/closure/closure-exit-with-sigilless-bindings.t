use Test;

# A closure's exit carries its sigilless/alias facts and captured `state`
# values back to the caller. Each family has its own latch, so a program
# with only one of them skips the others' per-call work (#21149); these
# check that each family still works while the others are present.

plan 6;

sub id(\v) { my \w = v; w }
is id(3), 3, 'a sigilless binding';

my @a = 1, 2;
my &push-through = { my \h = @a; h.push: 3 };
push-through();
is-deeply @a, [1, 2, 3], 'a closure writes through a sigilless alias of an outer array';

my $x = 1;
my &rebind = { my $y = 10; $x := $y };
rebind();
is $x, 10, 'a closure rebinds a captured scalar';

sub counter { state $n = 0; my &c = { $n++ }; c(); $n }
is-deeply (counter() xx 3).List, (1, 2, 3), 'a closure writes a captured state variable';

my \ro = 5;
my &try-write = { ro = 6 };
dies-ok { try-write() }, 'a sigilless binding of a value stays readonly in a closure';

class P { has $.v = 1; method bump { my &c = { $!v++ }; c(); $!v } }
is P.new.bump, 2, 'a closure in a method writes an attribute';
