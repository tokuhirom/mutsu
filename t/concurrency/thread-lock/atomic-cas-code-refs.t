use Test;

# `&atomic-*`, `&cas` and `&full-barrier` are compiled setting subs with an
# `is rw` target (ADR-20164, option A on #20164): calling one writes back to
# the caller's container as the direct call does. Results checked against
# rakudo 2026.11; their `.signature` differs from rakudo's proto (divergence C19).

plan 14;

ok (all <atomic-fetch atomic-assign atomic-fetch-inc atomic-fetch-dec atomic-inc-fetch
         atomic-dec-fetch atomic-fetch-add atomic-fetch-sub atomic-add-fetch atomic-sub-fetch
         cas full-barrier>.map({ ::("&$_") ~~ Sub })),
    'every atomic routine, cas and full-barrier is a Sub';

my atomicint $x = 1;
is &atomic-fetch-inc($x), 1, '&atomic-fetch-inc returns the old value';
is $x, 2, '... and writes the caller\'s container';
is &atomic-add-fetch($x, 5), 7, '&atomic-add-fetch returns the new value';
is &atomic-fetch($x), 7, '&atomic-fetch reads it';
is &atomic-assign($x, 3), 3, '&atomic-assign returns the value';
is $x, 3, '... and stores it';
is &atomic-dec-fetch($x), 2, '&atomic-dec-fetch';

my $y = 7;
is &cas($y, 7, 9), 7, '&cas with expected and new values returns the old value';
is $y, 9, '... and swaps';
is &cas($y, -> $v { $v * 2 }), 18, '&cas with a code block returns the new value';
is $y, 18, '... and stores it';
throws-like { &cas($y) }, Exception,
    message => 'Too few positionals passed; expected 2 or 3 arguments but got 1',
    '&cas with one argument fails as rakudo does';
{
    sub cas(|) { 'mine' }
    is &cas($y, 1, 2), 'mine', 'a routine the program declares wins';
}
