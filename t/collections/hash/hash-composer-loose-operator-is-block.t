use Test;

# Braces compose a hash only when they hold a list of pairs. An operator looser
# than the comma, or a second statement, makes them a block (#24119).
# This file passes under both mutsu and raku.

plan 18;

for '{a => 1 X 2}', '{a => 1, b => 2 Z 3}', '{a => 1, 2 ... 5}', '{a => 1 and 2}',
    '{:a X 2}', '{a => 1, 2 X 3}', '{;a => 1}', '{a => my $x = 5}' -> $code {
    isa-ok EVAL("($code)"), Block, $code;
}
for '{a => 1; b => 2}', '{:a; :b}' -> $code {
    isa-ok EVAL("($code)"), Block, $code;
}
for '{a => 1}', '{a => 1;}', '{a => 1, b => 2, }', '{:a, :b}', '{a => 1 + 2}', '{a => (1 X 2)}',
    '{a => 1 ?? 2 !! 3}', '{a => b => 1}' -> $code {
    isa-ok EVAL("($code)"), Hash, $code;
}
