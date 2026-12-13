use Test;

# An inline `:s` / `:sigspace` in a `token` or `regex` calls the grammar's own
# `ws`, exactly as a `rule`'s significant whitespace does: in rakudo both are
# the same `<.ws>` method call. A grammar that skips `#` comments in its `ws`
# (RDF::Turtle) used to have them skipped only in its `rule`s.

plan 9;

grammar TokenWs {
    regex TOP {:s <w> <w> }
    token w { ':' \w+ }
    token ws { [ ' ' | \n | '#' \V+ \n ]* }
}
ok TokenWs.parse(":d #x\n:e"), 'regex {:s ...} runs a token ws';
ok TokenWs.parse(":d :e"),     'plain whitespace still separates';

grammar TokenWsInToken {
    token TOP {:s <w> <w> }
    token w { ':' \w+ }
    token ws { [ ' ' | \n | '#' \V+ \n ]* }
}
ok TokenWsInToken.parse(":d #x\n:e"), 'token {:s ...} runs a token ws';

grammar MethodWs {
    regex TOP {:s <w> <w> }
    token w { ':' \w+ }
    token customws { [ ' ' | \n | '#' \V+ \n ]* }
    method ws() { self.customws }
}
ok MethodWs.parse(":d #x\n:e"), 'regex {:s ...} runs a method ws';

grammar Counting {
    regex TOP {:s <w> <w> <w> }
    token w { ':' \w+ }
    method ws() { $*N++; self.customws }
    token customws { \s* }
}
my $*N = 0;
ok Counting.parse(":a :b :c"), 'a counting ws parses';
ok $*N >= 2, 'the grammar ws ran for each sigspace position';

grammar Inherited is TokenWs {
    regex TOP {:s <w> <w> <w> }
}
ok Inherited.parse(":a # x\n:b :c"), 'an inherited ws applies to :s in a subclass';

grammar NoWs {
    regex TOP {:s <w> <w> }
    token w { ':' \w+ }
}
nok NoWs.parse(":d #x\n:e"), 'without a grammar ws, a comment is not whitespace';
ok NoWs.parse(":d :e"), 'and the built-in ws still applies';
