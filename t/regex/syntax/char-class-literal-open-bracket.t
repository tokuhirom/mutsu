use Test;

# Inside a character class a `[` is an ordinary member, so `<-[[]>` inside a
# `[ ... ]` group does not unbalance the group (DOM::Tiny's CSS `name` token
# `<-[\\,.#:[\ )>~+]>`, found by the REA-only ecosystem sweep).

plan 5;

is ~('b[' ~~ /[ x || <-[[]> ]+/), 'b', 'negated class with [ inside an alternation group';
is ~('b[' ~~ /[ <-[[]> ]+/), 'b', 'inside a plain group';
is ~('b[' ~~ /[<[a..z] + [\[]>]+/), 'b[', 'class union with an escaped [';
is ~('ab]' ~~ /[ <-[\]]> ]+/), 'ab', 'escaped ] member';

grammar Css {
    token TOP { '#' <name> }
    token name { [ <.escape> \s || '\\' . || <-[\\,.#:[\ )>~+]> ]+ } #]
    token escape {
        | '\\' <-[0..9 a..f A..F]>
        | '\\' <[0..9 a..f A..F]> ** 1..6
    }
}
is ~Css.parse('#main')<name>, 'main', 'DOM::Tiny-shaped id selector';
