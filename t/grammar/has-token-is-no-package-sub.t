use Test;

# A rule of a grammar is a method of it: `G::word()` names a routine of the
# package `G`, which only an `our token` is (#24889).

plan 9;

grammar G {
    token word { \w+ }
    rule phrase { <word> }
    regex any { .* }
    our token shared { \w+ }
    our regex given($text) { $text }
}

for <word phrase any> -> $name {
    my $call = "G::{$name}()";
    throws-like { EVAL $call }, X::AdHoc,
        "$call finds no routine",
        message => "Could not find symbol '&$name' in 'G'";
}
throws-like { G::word('a') }, X::AdHoc, 'nor with an argument',
    message => "Could not find symbol '&word' in 'G'";
throws-like { G::shared() }, X::AdHoc, 'an `our token` is found, and misses its cursor',
    message => /'Too few positionals passed; expected 1 argument but got 0'/;

grammar H {
    method TOP { G::shared(self) }
}
is ~H.parse('abc'), 'abc', 'and matches at the cursor it is given';

grammar I {
    method TOP { G::word(self) }
}
throws-like { I.parse('abc') }, X::AdHoc, 'which does not make the other one found',
    message => "Could not find symbol '&word' in 'G'";
is ~G.parse('abc', :rule<word>), 'abc', 'the rule itself is a method as before';

grammar J {
    method TOP { G::given(self, 'ab') }
}
is ~J.parse('ab'), 'ab', 'an `our regex` binds the arguments after the cursor';
