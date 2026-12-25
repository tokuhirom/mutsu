use v6;
use Test;

# The atom of a counted or separated quantifier may hold code, spaces and
# quotes of any shape (#23986).

plan 6;

my @seen;
{
    @seen = ();
    ok "a,a" ~~ / [a { @seen.push: 'b' }]+ % "," /, 'a block in a separated group';
    is-deeply @seen, ['b', 'b'], '... runs per iteration';
}
{
    @seen = ();
    ok "aa" ~~ / ^ [a { @seen.push: 'b' }] ** 2..* $ /, 'a block with spaces in a counted group';
    is-deeply @seen, ['b', 'b'], '... runs per iteration';
}
{
    ok "a a a" ~~ m:s/^ a ** 2..* $/, 'a counted atom under :sigspace';
    is ~$/, 'a a a', '... matches every item';
}
