use v6;
use Test;

# The name of an operator that nothing declares is a compile-time error where
# it is used as a value, as the name of any other routine is.

my @undeclared =
    '&infix:<foo>', '&prefix:<foo>', '&postfix:<foo>', '&circumfix:<a b>',
    '&postcircumfix:<a b>', '&infix:«foo»', '&infix:["foo"]', '&term:<foo>',
    '&trait_mod:<foo>', '&infix:<ff>', '&infix:<.=>', '&prefix:<abs>';
my @declared =
    '&infix:<+>', '&infix:<=>', '&infix:<≤>', '&infix:«<=»', '&infix:<andthen>',
    '&infix:<+=>', '&infix:<!%%>', '&infix:<R->', '&infix:<Z+>', '&infix:<»+»>',
    '&prefix:<[+]>', '&prefix:<temp>', '&postfix:<++>', '&postcircumfix:<{ }>',
    '&circumfix:<[ ]>', '&term:<now>';

plan @undeclared + @declared + 14;

for @undeclared -> $name {
    throws-like "if 0 \{ my \$x = $name }", X::Undeclared::Symbols, "$name is undeclared";
}
for @declared -> $name {
    lives-ok { EVAL "my \$x = $name" }, "$name is a routine";
}

{
    sub infix:<foo>($a, $b) { "$a-$b" }
    is &infix:<foo>(1, 2), '1-2', 'a declared operator';
    is &infix:<Rfoo>(1, 2), '2-1', 'a meta operator of a declared one';
    my &infix:<bar> = { $^a ~ $^b };
    is &infix:<bar>(1, 2), '12', 'an operator held by a variable';
}

is-deeply &circumfix:<[ ]>((1, 2)), [1, 2], '&circumfix:<[ ]>';
is-deeply &circumfix:<{ }>("a", 1), {a => 1}, '&circumfix:<{ }>';
is-deeply circumfix:<{ }>((1, 2, 3, 4)), {1 => 2, 3 => 4}, 'circumfix:<{ }>(…)';
is-deeply circumfix:<{ }>(), {}, 'circumfix:<{ }>()';
is circumfix:<:{ }>((1, 2)).keys.head.^name, 'Int', 'circumfix:<:{ }>(…)';
is &circumfix:<{ }>.name, 'circumfix:<{ }>', 'the name of a circumfix';
is prefix:<|>([1, 2]).raku, 'slip(1, 2)', 'prefix:<|>(…)';
is-deeply prefix:<|>(5), slip(5), 'prefix:<|>(…) of one item';
is-deeply ((1, 2), (3, 4)).map(&prefix:<|>), (1, 2, 3, 4).Seq, '.map(&prefix:<|>)';
is postfix:<ⁿ>(2, 3), 8, 'postfix:<ⁿ>(…)';
is &postfix:<ⁿ>(2, -1), 0.5, '&postfix:<ⁿ>';
