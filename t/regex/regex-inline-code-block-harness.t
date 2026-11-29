use Test;

# The bindings an inline `{ ... }` block runs with, and what it leaves behind
# (#12917: the engine's code-ran marker is shared and not installed as a
# lexical; `made` is restored around each block).

plan 9;

grammar G {
    token TOP { <word> { make $<word>.made ~ '!' } }
    token word { \w+ { make ~$/ } }
}
is G.parse('abc').made, 'abc!', 'a child make is visible to the parent block';
is G.parse('xyz').made, 'xyz!', 'and again on a fresh parse';

my $outer = 'kept';
grammar H {
    token TOP { (a) { $outer = 'changed-in-block'; make 1 } b }
}
ok H.parse('ab'), 'a block assigning an outer lexical parses';
is $outer, 'changed-in-block', 'the write reaches the outer lexical';

# A `:my` lexical written by one block and read by the next.
grammar K {
    token TOP { :my $n = 0; [ a { $n++ } ]+ { make $n } }
}
is K.parse('aaa').made, 3, ':my written by repeated blocks';

# A call after a block sees the match so far as `$/`.
grammar C {
    token TOP { ab { } <echo($/.Str)> }
    token echo($s) { <?{ $s eq 'ab' }> c }
}
ok C.parse('abc'), 'a call argument after a block reads $/';

# Nothing named after the engine's internal marker leaks into a block.
grammar L {
    token TOP { a { } { make MY::.keys.grep(*.starts-with("\0")).elems } }
}
is L.parse('a').made, 0, 'no internal marker is a visible lexical';

# A block that makes nothing leaves the rule unmade.
grammar N { token TOP { a { 1 } } }
nok N.parse('a').made.defined, 'a block without make leaves .made undefined';
is (my $r = 'q' ~~ / q { make 5 } /).made, 5, 'a regex block make';
