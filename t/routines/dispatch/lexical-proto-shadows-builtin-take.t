use Test;

# A routine the program declares under the name `take` shadows the builtin's
# code object: `&take` is the declared dispatcher, with its proto's signature
# (#20278). Without a declaration `&take` stays the builtin's callable form.

plan 5;

my $f = {
    my proto sub take(|) {*}
    my multi sub take(\v) { "mine {v}" }
    &take
}();
is $f.signature.raku, ':(|)', "a lexical proto's dispatcher answers the proto's signature";
is $f(1), 'mine 1', 'and dispatches to its candidate';

{
    sub take($x) { "user $x" }
    is &take(1), 'user 1', 'a declared sub named take wins for &take(...)';
    is take(2), 'user 2', 'and for take(...)';
}

is-deeply (gather { (1, 2).map(&take) }).List, (1, 2),
    'without a declaration &take is the builtin';
