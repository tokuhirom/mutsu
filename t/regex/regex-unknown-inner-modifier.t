use Test;

# A modifier inside a regex that no regex knows is refused at compile time,
# with an argument, a number or a `!` too (#23813).

plan 22;

for <:foo foo :foo(1) foo :!foo foo :1foo foo :P5(1) P5 :x(1) x :nth(2) nth :g g :global global
     :ii ii :mm mm :ss ss :samecase samecase> -> $written, $modifier {
    throws-like "/$written ab/", X::Syntax::Regex::UnrecognizedModifier, :$modifier, $written;
}
throws-like 'token t { a :foo(1) b }', X::Syntax::Regex::UnrecognizedModifier, 'in a token';
throws-like 'rx/a [:foo b]/', X::Syntax::Regex::UnrecognizedModifier, 'in a group';
for ':i', ':!i', ':0i', ':i(1)', ':ignorecase', ':ratchet', ':dba("x")' -> $known {
    ok EVAL("'ab' ~~ / $known ab/"), $known;
}
