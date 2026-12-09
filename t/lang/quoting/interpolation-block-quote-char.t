use Test;

# A `"…{ … }…"` closure whose body holds a quote character that opens no
# string (`<'>`, a one-word list) still ends at its own `}`: rakudo parses
# the closure in place (Typesafe::HTML's `.perl`).

plan 5;

is "a{ <'> }b", "a'b", 'an apostrophe word list inside a closure';
is "x{ q{it's}.subst(<'>, <\\'>) }y", "xit\\'sy", 'a substitution of an apostrophe';
is "a{ 1 + 1 }b{ "}" }c", 'a2b}c', 'a brace inside a nested string still nests';
is "{ ｢'｣ }", "'", 'a corner-bracket string';
is "<{ <" '> }>", '<" \'>', 'a double quote inside a word list';
