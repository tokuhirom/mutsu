use v6;
use Test;

# `<(` and `)>` in a `.trans` pattern say which part of the match is replaced;
# the text before the marker stays.

plan 6;

is "foobar".trans(/o <(o)>/ => "z"), "fozbar", "a string";
is "foobar".trans(/o <(o)>/ => { "z" }), "fozbar", "a callable";
is "foobar".trans([/o <(o)>/, "b"] => ["z", "c"]), "fozcar", "one of a list";
is "foo".trans(/<(f)> o/ => "X"), "Xoo", "an end marker";
throws-like { EVAL q[$_ = "a1b"; tr/\d/./] }, X::Backslash::UnrecognizedSequence,
    'tr/\d/./ is refused';
throws-like { EVAL q[$_ = "a1b"; tr/\z/./] }, X::Backslash::UnrecognizedSequence,
    'tr/\z/./ is refused';
