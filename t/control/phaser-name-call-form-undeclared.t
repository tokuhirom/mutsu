use Test;

# A phaser's keyword directly followed by `(` is a call of a routine of that
# name, not the phaser (#20213). With no such routine declared, rakudo rejects
# it at compile time as an undeclared routine. Checked against rakudo 2026.11.

plan 9;

for <BEGIN INIT CHECK ENTER END FIRST> -> $phaser {
    throws-like "say $phaser\(1 + 2)", X::Undeclared::Symbols,
        "$phaser\(...) with no routine of that name is an undeclared routine";
}

is (BEGIN (1 + 2)), 3, 'BEGIN with a space still takes a parenthesised statement';
my $x = BEGIN uc 'moin';
is $x, 'MOIN', 'a braceless BEGIN in an initializer is the phaser';
{
    sub BEGIN($v) { "mine $v" }
    is BEGIN(1), 'mine 1', 'a declared routine of the name is called';
}
