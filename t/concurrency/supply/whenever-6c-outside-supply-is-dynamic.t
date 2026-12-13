use v6.c;
use Test;

# Under 6.c a `whenever` that is not lexically inside a `supply`/`react` block
# is not a compile-time error: it finds the enclosing supply or react
# dynamically when the routine runs, and dies when there is none (rakudo; 6.d
# made it a compile-time error). Bailador's `watch` command and
# HTTP::Server::Ogre's `write-to` rely on it.

plan 4;

sub w($s) { whenever $s -> $v { emit $v * 2 } }
my $s = supply { w(Supply.from-list(1, 2)) };
is-deeply $s.list, (2, 4), 'a sub called inside a supply block taps into it';

my @got;
sub r($s) { whenever $s -> $v { @got.push: $v } }
react { r(Supply.from-list(<a b>)) }
is-deeply @got, [<a b>], 'a sub called inside a react block taps into it';

class C { method m($s) { whenever $s -> $v { emit "m$v" } } }
is-deeply (supply { C.m(Supply.from-list(1)) }).list, ('m1',), 'a method works too';

dies-ok { w(Supply.from-list(1)) }, 'running outside any supply/react dies';
