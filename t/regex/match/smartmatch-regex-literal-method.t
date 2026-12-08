use Test;

# A method call glued to a regex literal on the right of `~~` is a postfix on
# the literal (JS::Minify's `$x ~~ / \w /.Bool`, found by the REA-only
# ecosystem sweep). `~~` topicalizes its left side for the right side.

plan 3;

ok "a" ~~ / \w /.Bool, 'word character';
nok "-" ~~ / \w /.Bool, 'non-word character';
is ("a" ~~ /\w/.WHAT).^name, 'Bool', 'the postfix applies before the smartmatch';
