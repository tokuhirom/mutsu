use Test;

# #19939: a statement that begins with a hash composer can be the left
# operand of a symbolic infix, after its postfixes. Netease::MusicBox's
# `{ invalid_args => 2, ... }{$!type} // 1` was a parse error, which broke
# every module that loaded `MusicBox::Error`. Checked against rakudo.

plan 7;

sub code($t) {
    { invalid => 2, missing => 3 }{$t} // 1
}
is code('missing'), 3, 'a hit through a subscripted composer';
is code('other'), 1, '... and the // fallback';

sub angle() { { a => 2 }<a> + 40 }
is angle(), 42, 'an angle subscript, then +';

sub cat() { { a => 'x' }<a> ~ 'y' }
is cat(), 'xy', '~ after the composer';

sub keys-count() { { a => 1, b => 2 }.keys.elems * 10 }
is keys-count(), 20, 'a method chain, then *';

sub plain() { { a => 1 } }
is-deeply plain(), { a => 1 }, 'a bare composer is still a hash statement';

my $n = 0;
{ a => 1 }.keys.map({ $n++ }).eager if True;
is $n, 1, 'a statement modifier after the composer';
