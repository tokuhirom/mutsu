use v6;
use Test;

# A reversed operator keeps its base operator's level, reverses its
# associativity, and stays a chaining or a list operator (#23355).

plan 33;

# Chaining.
nok 1 R< 2 < 3, '`R<` then `<`';
ok 3 R< 2 < 5, '... both links hold';
nok 9 < 7 R< 5 < 6, '... after a comparison';
nok 3 > 2 R< 1, 'a reversed comparison takes the value before it';
ok "b" Rlt "a" lt "c", '`Rlt`';
ok 1 R== 1 == 1, '`R==`';
ok (3 R< 2) < 3, 'parentheses end the chain';
nok (* R< 2 < 5)(1), 'a chain with a `*`';
{
    my $n = 0;
    sub middle { $n++; 2 }
    my $ = 3 R< middle() < 5;
    is $n, 1, 'the middle operand runs once';
}

# Grouping within a level.
is 1 ~ 2 R~ 3 R~ 4 ~ 5, '14352', '`~` after `R~` takes one application';
is 1 ~ 2 R~ 3 ~ 4, '1324', '... and one';
is 1 - 2 R- 3 - 4, 4, '`-` and `R-`';
is 10 - 2 R- 3 R- 4 - 5 - 6 R- 7, 10 - (2 R- (((3 R- 4) - 5) - (6 R- 7))), '... a longer mix';
is 2 * 3 R/ 6 R/ 12 / 2, 2 * (3 R/ ((6 R/ 12) / 2)), '`/` and `R/`';
is 1 R- 2 - 3 R- 4, (1 R- 2) - (3 R- 4), '`R-` on both sides';

# List-associative operators.
is (1 R| 2 R| 3).raku, 'any(3, 2, 1)', '`R|`';
is (1 R& 2 R& 3).raku, 'all(3, 2, 1)', '`R&`';
is (1 R^ 2 R^ 3).raku, 'one(3, 2, 1)', '`R^`';
is (1 R| 2 & 3).raku, 'any(all(2, 3), 1)', 'a junction operand is one element';
is-deeply (1, 2 RZ 3, 4 RZ 5, 6).List, ((5, 3, 1), (6, 4, 2)), '`RZ`';
is-deeply (1, 2 RZ~ 3, 4 RZ~ 5, 6).List, ('531', '642'), '`RZ~`';
is (1, 2 RX 3, 4 RX 5, 6).elems, 8, '`RX`';
is-deeply (1, 2 RX 3, 4 RX 5, 6)[1], (5, 3, 2), '... a row';
is-deeply 1 R(|) 2 R(|) 3, set(1, 2, 3), '`R(|)`';
for '1 | 2 R| 3', '1 R| 2 | 3', '1 (|) 2 R(|) 3', '1 min 2 Rmin 3', '1 Rmin 2 min 3' {
    dies-ok { EVAL $_ }, "`$_` needs parentheses";
}

# Pairs and mixins.
is (1 R=> 2 => 3).raku, '(2 => 3) => 1', '`R=>` then `=>`';
is (1 => 2 R=> 3).raku, '3 => 1 => 2', '`=>` then `R=>`';
is (1 R=> 2 R=> 3).raku, '3 => 2 => 1', '`R=>` twice';
ok (1 Rbut Int) ~~ Int, '`Rbut`';
