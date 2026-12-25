use Test;

# `also does R` with a built-in role composes it as a header `does` does (#24201).

plan 7;

class Positions { also does Positional }
ok Positions ~~ Positional, 'also does Positional';
ok Positions.new ~~ Positional, '... for an instance';
nok Positions ~~ Associative, '... and no other role';
my @bound := Positions.new;
isa-ok @bound, Positions, 'it binds to an @ variable';

class Both { also does Iterable; also does Associative }
ok Both ~~ Iterable && Both ~~ Associative, 'two of them';
is Both.^roles.map(*.^name).sort.join(' '), 'Associative Iterable', '.^roles lists both, once';

is (sub ($x is readonly) { }).signature.gist, '($x)', 'is readonly is the default and is not shown';
