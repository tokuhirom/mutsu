use Test;

# Under `:s`, whitespace before the closing delimiter is significant even when
# it holds a newline: the pattern ends in `<.ws>`. mutsu dropped it for a
# multi-line pattern, so a `%%` separator lost the `<.ws>` after it and
# `regex { :s\n [ ... ]+ %% ';'\n }` stopped after the first item
# (RDF::Turtle's predicateObjectList).

plan 6;

my token q { ':' <[a..z]> }

is (":l :m ; :n :o" ~~ /:s [ <q> <q> ]+ %% ';'
/).Str, ":l :m ; :n :o", 'a %% separator keeps its trailing <.ws> on a new line';
is (":l :m ; :n :o" ~~ /:s [ <q> <q> ]+ % ';'
/).Str, ":l :m ; :n :o", 'and a % separator';
is ("a b  x" ~~ /:s a b
/).Str, "a b  ", 'trailing whitespace with a newline matches <.ws>';
is ("a b  x" ~~ /:s a b/).Str, "a b", 'no trailing whitespace, no trailing <.ws>';

grammar G {
    regex pol { :s
        [ <q> <q> ]+ %% ';'
    }
    token q { ':' <[a..z]> }
}
ok G.parse(":l :m ; :n :o", :rule<pol>), 'a multi-line regex body with a separator';

grammar H {
    token TOP {:s a b
    }
}
is H.subparse("a b  x").Str, "a b  ", 'a multi-line token body ends in <.ws>';
