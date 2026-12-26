use v6;
use Test;

# A built-in multi method with one candidate lists that candidate, with the
# place it is declared at, and not its proto (sourcery, #24431).

plan 8;

my @c := Mu.^lookup('Numeric').candidates;
is @c.elems, 1, 'Mu.Numeric has one candidate';
is @c[0].signature.gist, '(Mu:U \v:: *%_)', '... with its own signature';
like @c[0].file, / 'core.c/Mu.rakumod' $ /, '... and file';
isa-ok @c[0].line, Int, '... and line';
ok @c[0].multi, '... and it is a multi';

is Str.^can('Numeric').map({ .cando(\(Str)).elems }).join(' '), '1 1',
    'both levels of Str.^can("Numeric") accept a Str type object';
is Str.^can('Numeric').map({ .cando(\(Str))[0].file }).unique.elems, 1,
    '... through the same candidate';
is Any.^lookup('flat').candidates[0].signature.gist, '($:: *%_)', 'Any.flat lists its candidate';
