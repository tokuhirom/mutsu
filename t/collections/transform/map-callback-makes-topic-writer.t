use v6;
use Test;

# A block made in the callback of a `.map` or a `.grep` writes the element the
# callback was called on, also when it runs after the callback has returned.

plan 10;

{ my @a = ^3; await @a.map: { start { $_++ } }; is-deeply @a, [1, 2, 3], 'start in a map' }
{ my @a = ^3; await @a.map: { Promise.start({ $_ = 9 }) }; is-deeply @a, [9, 9, 9], 'Promise.start' }
{ my @a = ^3; await @a.map: { start { cas($_, { $_ + 1 }) } }; is-deeply @a, [1, 2, 3], 'cas in a start' }
{ my @a = ^3; my @c = @a.map: { my $b = { $_++ }; $b }; @c[1](); is-deeply @a, [0, 2, 2], 'a block' }
{ my @a = ^3; my @c = @a.map: { -> { $_++ } }; $_() for @c; is-deeply @a, [1, 2, 3], 'a pointy block' }
{ my @a = ^3; my &c; @a.grep({ &c = { $_++ }; True }).eager; c(); is-deeply @a, [0, 1, 3], 'a grep' }
{ my @a = ^3; my @c = @a».&{ -> { $_++ } }; $_() for @c; is-deeply @a, [1, 2, 3], 'a hyper' }
{ my @a = ^3; my @c = @a.map: { $_ = 5; my $b = { $_++ }; $b }; @c[0](); is-deeply @a, [6, 5, 5], 'after a write of the callback' }
{ my Int @a = 1, 2; my @c = @a.map: { -> { $_ = 'x' } }; dies-ok { @c[0]() }, 'the declared type is checked'; is-deeply @a.List, (1, 2), 'and nothing is stored' }
