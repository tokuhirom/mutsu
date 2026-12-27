use v6;
use Test;

# The `S` (sequential) metaoperator takes the infixes the other
# metaoperators take, and stands before and after another metaoperator.

plan 47;

# Over an assignment.
{ my $x = 1; $x S+= 2; is $x, 3, 'S+='; }
{ my $x = 1; $x S~= 2; is $x, '12', 'S~='; }
{ my $x; $x S//= 2; is $x, 2, 'S//='; }
{ my $x = 1; $x S&&= 2; is $x, 2, 'S&&='; }
{ my $x = 5; $x S-= 2; $x S*= 3; $x S**= 2; is $x, 81, 'S-=, S*= and S**='; }
{ my $x = 5; $x Smax= 9; is $x, 9, 'Smax='; }
{ my $x = 5; $x Sdiv= 2; is $x, 2, 'Sdiv='; }
{ my $x = 5; $x S[+]= 2; is $x, 7, 'S[+]='; }
{ my @a = 1, 2; @a ZS+= 3, 4; is @a, (4, 6), 'ZS+='; }

# Over the power level, which is right associative.
is (4 S** 2), 16, 'S**';
is (2 S** 3 S** 2), 512, 'S** is right associative';
is (2 S** 3 ** 2), 512, 'S** before **';
is (-2 S** 2), -4, 'S** is tighter than a prefix';

# The pair constructor.
is (5 S=> 3).raku, '5 => 3', 'S=>';
is ("a" S=> 3 S=> 4).raku, ("a" => (3 => 4)).raku, 'S=> is right associative';

# In brackets, and over them.
is (1 [S+] 2), 3, '[S+]';
is (1 [S..] 3), 1..3, '[S..]';
is (1 S[+] 2), 3, 'S[+]';
is (1 S[R-] 2), 1, 'S[R-]';
is ([S+] 1, 2), 3, 'a reduction with S+';

# Beside another metaoperator.
is (1 SR- 2), 1, 'SR-';
is (1 RS- 2), 1, 'RS-';
is (1 RSR- 2), -1, 'RSR-';
is (1 SS+ 2), 3, 'SS+';
is ((1, 2) ZS+ (3, 4)), (4, 6), 'ZS+';
is ((1, 2) SZ+ (3, 4)), (4, 6), 'SZ+';
is ((1, 2) XS+ (3, 4)), (4, 5, 5, 6), 'XS+';
is ((1, 2) SX~ (3, 4)), <13 14 23 24>, 'SX~';
is ((1, 2) ZSmax (3, 0)), (3, 2), 'ZSmax';
is ((1, 2) S>>+<< (3, 4)), (4, 6), 'S>>+<<';
is ((1, 2) »S+» (3, 4)), (4, 6), '»S+»';
is (1 S!== 2), True, 'S!==';
is (1 S!eq 2), True, 'S!eq';

# A declared infix that starts with `S` is the longer token.
{
    sub infix:<Sx>($a, $b) { "sx$a$b" }
    is (1 Sx 2), 'sx12', 'a declared infix Sx';
    is (1 RSx 2), 'sx21', 'and R over it';
}

# What rakudo refuses.
sub refused($code, $class, $text) {
    my $error;
    { EVAL $code; CATCH { default { $error = $_ } } }
    is $error.^name, $class, "$code: $class";
    ok $error.message.contains($text), "$code: the message";
}
refused 'my $x; $x S:= 2', 'X::Syntax::CannotMeta',
    'Cannot sequence the args of := because list assignment operators are too fiddly';
refused 'my @a; @a S,= 1, 2', 'X::Syntax::CannotMeta',
    'Cannot sequence the args of = because list assignment operators are too fiddly';
refused 'my @a = 1, 2; @a SZ+= 3, 4', 'X::Syntax::CannotMeta',
    'Cannot sequence the args of = because list assignment operators are too fiddly';
refused 'my $x; $x S.= new', 'X::Syntax::CannotMeta',
    'Cannot sequence the args of .= because dotty-infix operators are too fiddly';
refused '1 S?? 2 !! 3', 'X::Syntax::CannotMeta',
    'because ternary operators are too fiddly';
refused '1 S max 2', 'X::Syntax::Missing', 'Missing infix inside S';
