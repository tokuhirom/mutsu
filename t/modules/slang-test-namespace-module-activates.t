use v6.e.PREVIEW;
use lib 't/lib';
use Test;

# A module under `Test::` whose `sub EXPORT` activates a slang loads when the
# parser reaches its `use` (#20290, Test::Async::Decl): the parse can activate
# the slang no other way.

plan 2;

{
    use Test::DoubledLiteralSlang;
    is 12, '1212', 'the slang is active after the use';
}
is 12, 12, 'and ends with the block';
