use Test;

# `@list».(args)` calls a Junction element of callables by autothreading the
# call, as `$j(args)` does (#20447).

plan 6;

my $j = any({ $_ > 1 }, { $_ < 0 });
my @t = ($j,);
ok so(all @t».(2)), 'an any() of blocks: one matches';
nok so(all @t».(0.5)), 'an any() of blocks: none matches';

my @mixed = ({ $_ %% 2 }, all({ $_ > 0 }, { $_ < 10 }));
ok so(all @mixed».(4)), 'a plain block and an all() of blocks';
nok so(all @mixed».(12)), 'the all() fails on one eigenstate';

my @r = @t».(-3);
isa-ok @r[0], Junction, 'the element\'s result is a Junction';

# Concurrent::File::Find's filter shape: a list of tests, one an any() of types.
my @types = { .so }, { .defined };
my @tests;
@tests.append(@types.any);
@tests.append({ $_ ne 'skip' });
is ('a', 'skip', '', 'b').grep({ all @tests».($_) }).join(','), 'a,,b',
    'filtering through a list holding an any() of blocks';
