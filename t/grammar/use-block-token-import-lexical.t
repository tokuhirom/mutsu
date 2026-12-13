use Test;
use lib 't/lib';

# A `use` inside a block imports an exported token or regex for that block
# only, as it does a sub (#21409). Expected answers are rakudo 2026.11's.

plan 4;

{
    use BlockTokenImport;
    ok "12" ~~ /<DIGS>/, 'the imported token matches inside the block';
}
nok (try "12" ~~ /<DIGS>/), '... and is gone after the block';

{
    use BlockTokenImport :w;
    is ~("ab" ~~ /<WORD>/), 'ab', 'a tagged regex import matches inside its block';
}
nok (try "ab" ~~ /<WORD>/), '... and is gone after the block';
