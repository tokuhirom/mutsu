use v6;
use Test;

# `split`, the sub, takes a named regex as the method does (#24241).

plan 5;

my regex plain { D }
is split(&plain, "aDb").join('|'), 'a|b', 'a named regex';
is split([&plain, "x"], "aDbxc").join('|'), 'a|b|c', 'in a list of splitters';
is split(&plain, "aDbDc", 2).join('|'), 'a|bDc', 'with a limit';

my $calls = 0;
my regex wrapped { D }
&wrapped.wrap(-> |c { $calls++; callsame });
is split(&wrapped, "aDb").join('|'), 'a|b', 'a wrapped regex';
ok $calls > 0, 'runs its wrapper';
