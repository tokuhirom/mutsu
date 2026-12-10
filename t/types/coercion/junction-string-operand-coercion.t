use Test;

# A Junction operand of a string operator is coerced per eigenstate, so an
# object eigenstate answers through its own `.Str` (Perl6::TypeGraph's
# `$t.super.any eq 'List'` over objects that `handles <Str>`).

plan 12;

class U { has $.name; method Str { $!name } }
class H { has Str $.name handles <Str> }

my $u = U.new(name => 'L');
my $v = U.new(name => 'M');

ok so(any($u, $v) eq 'L'), 'any(obj) eq Str calls each eigenstate .Str';
ok so('M' eq any($u, $v)), 'Str eq any(obj), junction on the right';
nok so(all($u, $v) eq 'L'), 'all(obj) eq Str is False when one differs';
nok so(any($u, $v) ne 'L'), 'ne is the negated eq over the junction';
ok so(any($u) lt 'Z'), 'lt threads too';

my @h = H.new(name => 'List'), H.new(name => 'Cool');
ok so(@h.any eq 'List'), '.any over objects that handle Str';

is (any($u) ~ 'x').raku, any('Lx').raku, 'infix ~ stringifies an object eigenstate';
is ('x' ~ any($u, $v)).raku, any('xL', 'xM').raku, 'infix ~ with the junction on the right';

my $j = any($u, $v);
is "<$j>".raku, any('<L>', '<M>').raku, 'interpolation autothreads over the junction';
isa-ok "$j", Junction, 'a lone junction interpolates to a Junction';
my $k = any(1, 2);
is "a$k-$k".raku, any('a1-1', 'a1-2', 'a2-1', 'a2-2').raku,
    'two junction pieces of one kind thread into one flat junction';
is "plain $u", 'plain L', 'an object piece without a junction is unchanged';
