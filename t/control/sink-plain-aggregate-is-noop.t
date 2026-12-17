use Test;

# A sunk plain Array or Hash sinks to nothing (the value of a statement-level
# `@a.push(...)` is the array itself); a composed role's `sink` still runs,
# and a lazy array is not forced.

plan 7;

my @a;
@a.push($_) for ^5;
is @a.elems, 5, 'a sunk push keeps its effect';
@a.append(5, 6);
is @a.elems, 7, 'a sunk append';

my %h = a => 1;
%h.push: (b => 2);
is %h.elems, 2, 'a sunk plain hash and hash push';

my $sunk = 0;
role Sinky { method sink { $sunk++ } }
my @r does Sinky;
@r.push(1);
ok $sunk >= 1, 'a composed role sink still runs';

my @lazy = 1..*;
@lazy.unshift(0);
is @lazy[0..2], (0, 1, 2), 'a sunk lazy array is not forced';

my $n = 0;
for ^1000 { my @x; @x.push($_); $n += @x.elems }
is $n, 1000, 'sunk push in a hot loop';

sub f() { my @z = 1, 2; @z }
f();
pass 'a sunk returned array';
