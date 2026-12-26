use Test;

# A signature shows a default of operators over literals as its value (#24299).

plan 11;

is :($x = 3 + 4).raku, ':($x = 7)', 'addition';
is :($x = (3 + 4) * 2).raku, ':($x = 14)', 'nested';
is :($x = -5).raku, ':($x = -5)', 'negation';
is :($x = 1/3).raku, ':($x = <1/3>)', 'a Rat';
is :($x = !True).raku, ':($x = Bool::False)', '!True';
is :($x = "a" ~ "b").raku, ':($x = "ab")', 'concatenation';
is :($x = 3 < 4).raku, ':($x = Bool::True)', 'comparison';
is :(:$x = 1 + 1).raku, ':(:$x = 2)', 'a named parameter';
is (sub ($x = 2 ** 3) { }).signature.gist, '($x = 8)', 'the signature of a sub';
is :($x = $_ + 1).raku, ':($x = Code.new)', 'an expression with a variable runs';
is :($x = "a".uc).raku, ':($x = Code.new)', 'a method call runs';
