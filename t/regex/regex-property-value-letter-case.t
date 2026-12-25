use Test;

# The value in `<:Property<value>>` is compared to the letter.
plan 9;

ok "a" ~~ /<:Script<Latin>>/, 'the script';
nok "a" ~~ /<:Script<latin>>/, '... in lower case';
nok "a" ~~ /<:Script<Latn>>/, '... by its short name';
ok "a" ~~ /<:General_Category<Ll>>/, 'the general category';
ok "5" ~~ /<:Numeric_Type<Decimal>>/, 'the numeric type';
nok "5" ~~ /<:Numeric_Type<decimal>>/, '... in lower case';
ok "a" ~~ /<:Block("Basic Latin")>/, 'the block';
nok "a" ~~ /<:Block("basic latin")>/, '... in lower case';
nok "ab" ~~ /<+:Script<latin>>/, 'inside a character class';
