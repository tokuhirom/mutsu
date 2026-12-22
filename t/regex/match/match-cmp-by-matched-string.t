use Test;

# `cmp`, `before` and `after` compare a Match by the string it matched
# (`$0 cmp $1` answered Same for any two captures).

plan 17;

"ab12" ~~ /(.)(.)(.)(.)/;
is $0 cmp $1, Less, 'Match cmp Match';
is $1 cmp $0, More, '... the other way';
is $0 cmp $0, Same, '... with itself';
is $2 cmp $3, Less, '... on digits';
is $/ cmp $0, More, 'the longer match';
is $0 cmp 'b', Less, 'Match cmp Str';
is 'b' cmp $0, More, 'Str cmp Match';
ok $0 before $1, 'before';
nok $1 before $0, '... not the other way';
ok $1 after $0, 'after';
is ($1, $0).sort(&infix:<cmp>).join, 'ab', 'sort with infix:<cmp>';
is ($1, $0).minpairs.head.key, 1, 'minpairs of captures';

"9 10" ~~ /(\d+) \s (\d+)/;
is $0 cmp $1, More, 'numeric-looking matches compare as strings';

"ab" ~~ /((.)(.))/;
is $0 cmp 'ab', Same, 'a match with captures of its own';
is $0 cmp $0[0], More, '... against a part of it';

ok (1, 2) before (1, 3), 'before compares lists element by element';
ok (1, 3) after (1, 2, 0), 'after too';
