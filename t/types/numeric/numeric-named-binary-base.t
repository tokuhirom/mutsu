use Test;

# Radix arguments that name a system or do not fit, and `:16(Type)` (#23646).

plan 13;

throws-like { "1".parse-base(99999999999999999999) }, X::Syntax::Number::RadixOutOfRange,
    'a radix wider than 64 bits';
is 5.base("camel"), "🐫🐪🐫", 'base("camel")';
is 5.base("camel").chars, 3, '... writes a character a digit';
is 5.base("camel").parse-base("camel"), 5, '... and parse-base("camel") reads it back';
is 6.base("beer"), "🍻🍻🍺", 'the same for "beer"';
is 0.base("beer").chars, 1, 'zero has one digit';
dies-ok { "one two".parse-base("camel") }, 'text that is not made of camels';
dies-ok { "a".parse-base("nope") }, 'an unknown name';

for Str, Int, Any -> \type {
    throws-like { :16(type) }, X::Multi::NoMatch, ":16({type.^name}) has no candidate";
}
throws-like 'q:b(1)<a>', X::AdHoc, message => /'Invalid adverb value'/, 'a quote adverb with a value';
is q:to/X/.chars, 2, 'a heredoc is not affected';
a
X
