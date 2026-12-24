use Test;

# A `constant` is set when the program is compiled (#23529).

plan 10;

if 0 { constant InBranch = 5 }
is InBranch, 5, 'a constant in a branch that never runs';

sub never-called { constant InSub = -9 }
is InSub, -9, 'a constant in a sub that is never called';
is OUR::InSub, -9, 'and through OUR::';

if 0 { constant InBranch2 = 2 + 3 * 4 }
is InBranch2, 14, 'a computed one';

if 0 { constant $scalar = 'text' }
is $OUR::scalar, 'text', 'a constant with a $ sigil';

{ constant InBlock = 7; is InBlock, 7, 'a constant in a block that runs' }
is InBlock, 7, 'and after the block';

sub counts { constant Once = ++(state $calls); Once }
is-deeply (counts, counts), (1, 1), 'an initializer runs once';

{
    my constant Hidden = 1;
    is Hidden, 1, 'a my constant in its block';
}
nok OUR::<Hidden>:exists, 'a my constant is not in the package';
