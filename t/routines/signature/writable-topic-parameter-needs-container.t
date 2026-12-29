use Test;

# `given`, `with` and `if` bind a `<->` parameter to the container of their
# topic, and refuse a topic that is only a value.

plan 14;

sub value { 5 }
sub place is rw { state $s = 1; $s }
class C { has $.ro = 5; has $.rw is rw = 5; method m { 5 } }
my $o = C.new;
my @a = 1, 2;

dies-ok { given value() <-> $x { $x } }, 'the value of a sub';
dies-ok { given $o.m <-> $x { $x } }, 'the value of a method';
dies-ok { given $o.ro <-> $x { $x } }, 'a read-only attribute';
dies-ok { given 1 + 1 <-> $x { $x } }, 'the value of an operator';
dies-ok { given @a.elems <-> $x { $x } }, 'the value of a built-in method';
dies-ok { my \z = 5; given z <-> $x { $x } }, 'a sigilless name of a value';
dies-ok { given Int <-> $x { $x } }, 'a type object';

given place() <-> $x { $x = 7 }
is place(), 7, 'the container an `is rw` sub answers';
given $o.rw <-> $x { $x = 6 }
is $o.rw, 6, 'an `is rw` attribute';
given @a.head <-> $x { $x = 9 }
is-deeply @a, [9, 2], 'the element .head answers';
given @a.first(2) <-> $x { $x = 8 }
is-deeply @a, [9, 8], 'the element .first answers';
{
    my $y = 5;
    my \z := $y;
    given z <-> $x { $x = 1 }
    is $y, 1, 'a sigilless name of a variable';
    given $y.item <-> $x { is $x, 1, '.item of a variable' }
    given item($y) <-> $x { is $x, 1, 'item() of a variable' }
}
