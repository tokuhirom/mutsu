use v6;
use Test;

# A grammar's own token that has the name of a built-in character class is
# called by `<+upper>` as a token of any other name is, and a class with a sign
# may stand after `<?` and after an alias.

plan 27;

grammar Two { token upper { '1b' }; token TOP { <+upper> } }
is Two.subparse('1b'), '1b', 'the whole match of the token counts';

grammar Minus { token upper { '1b' }; token TOP { <+upper -[2]>+ } }
is Minus.subparse('1b1b1'), '1b1b', '... with a subtraction, repeated';

grammar Taken { token upper { '1b' }; token TOP { <+upper -[1]> } }
nok Taken.subparse('1b'), '... and a subtraction of its first character';

grammar Union { token upper { '1b' }; token TOP { <+upper +digit>+ } }
is Union.subparse('21b3c'), '21b3', '... united with a built-in class';

grammar Bracket { token upper { '1b' }; token TOP { <[1] +upper> } }
is Bracket.subparse('1b'), '1b', '... united with a bracketed class before it';

grammar Longest { token upper { '1bcd' }; token TOP { <+upper> | '1bc' } }
is Longest.subparse('1bcd'), '1bcd', '... and its length ranks the alternatives';

grammar Code { token upper { \d \w }; token TOP { <+upper>+ % ',' } }
is Code.subparse('1b,2c,3'), '1b,2c', 'a token made of classes';

grammar Proto { proto token upper {*}; token upper:sym<a> { '1b' }; token TOP { <+upper> } }
is Proto.subparse('1b'), '1b', 'a proto token';

grammar Empty { token upper { '' }; token TOP { <+upper> 'a' } }
is Empty.subparse('a'), 'a', 'a token that matches nothing';

grammar NotEmpty { token upper { '' }; token TOP { <-upper> } }
nok NotEmpty.subparse('a'), '... is a match for a negation, too';

grammar NotUser { token vow { '' }; token TOP { <-vow> } }
nok NotUser.subparse('a'), '... under any name';

grammar Lead { token vow { '1b' }; token TOP { <-vow +[1]> } }
is Lead.subparse('1b'), '1', 'a class united with a negated token';

grammar Plain { token TOP { <+upper>+ } }
is Plain.subparse('ABc'), 'AB', 'without a token of its own, the built-in class';

is 'a1' ~~ /<?+alpha>./, 'a', '<?+alpha>';
is 'a1' ~~ /<?-alpha>./, '1', '<?-alpha>';
is 'a1' ~~ /<?+[1]>./, '1', '<?+[1]>';
is 'ba' ~~ /<?+alpha -[b]>./, 'a', '<?+alpha -[b]>';
is 'a1' ~~ /<?-:L>./, '1', '<?-:L>';
nok 'a' ~~ /a<?-alpha>/, '<?-alpha> needs a character';

is ('1a' ~~ /<x=+alpha>/)<x>, 'a', '<x=+alpha>';
is ('a1' ~~ /<x=-alpha>/)<x>, '1', '<x=-alpha>';
is ('-a1' ~~ /<x=+alpha +digit>/)<x>, 'a', '<x=+alpha +digit>';
is ('a1' ~~ /<x=+:N>/)<x>, '1', '<x=+:N>';
is ('a-b' ~~ /<x=+alpha +[-]>+/)<x>.elems, 3, 'a quantified alias captures each character';

grammar Alias { token upper { '1b' }; token TOP { <x=+upper> } }
is Alias.subparse('1b')<x>, '1b', 'an alias of a class that calls a token';

grammar Ahead { token upper { '1b' }; token TOP { <?+upper> . } }
is Ahead.subparse('1b'), '1', 'a lookahead at a class that calls a token';
nok Ahead.subparse('1c'), '... that does not match';
