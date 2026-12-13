use v6;
use Test;

# `.fill :preserve` -- a topic method call, whitespace, then a colonpair --
# passes the colonpair as a named argument, as `$_.fill :preserve` does. It
# was read as the colon argument list `.fill: preserve`, a bareword Str
# argument (Cairo's README example). Identical under raku.

plan 8;

class C {
    multi method fill(:$preserve!) { "preserve $preserve" }
    multi method fill() { "plain" }
    method m(*@a, *%h) { "@a[] | " ~ %h.sort.map({ "{.key}={.value}" }).join(",") }
}

given C.new {
    is .fill(:preserve), "preserve True", "parenthesized adverb";
    is (.fill :preserve), "preserve True", "space then adverb";
    is .fill, "plain", "no arguments";
    is (.m :a :b), " | a=True,b=True", "adjacent adverbs";
    is (.m :e(3) :f<x>), " | e=3,f=x", "adverbs with values";
    is (.m: :c), " | c=True", "colon argument list with a colonpair";
    is (.m: 1, :d), "1 | d=True", "colon argument list with a positional";
}
is (.m :i for C.new).join, " | i=True", "inside a statement modifier loop";
