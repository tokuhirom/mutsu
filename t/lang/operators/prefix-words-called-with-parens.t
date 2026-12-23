use Test;

# `lazy(...)`, with the parenthesis right after the word, is a call of a
# routine `lazy`, which no core routine is (#23324).

my @prefixes = <lazy eager hyper race sink quietly start do gather>;
plan @prefixes + 11;

for @prefixes -> $word {
    throws-like { EVAL "my \$ran = $word\(1, 2)" }, X::Undeclared::Symbols, "$word\(...)";
}

is (lazy (1, 2, 3))[2], 3, 'lazy with a space is the prefix';
is-deeply (eager (1, 2, 3)).List, (1, 2, 3), 'eager with a space is the prefix';
is (await start (3)), 3, 'start with a space is the prefix';
is-deeply (quietly (3)), 3, 'quietly with a space is the prefix';
is-deeply (lazy => 1).key, 'lazy', 'a pair key';
{
    sub lazy($x) { "L$x" }
    sub sink($x) { "S$x" }
    sub start($x) { "T$x" }
    sub quietly($x) { "Q$x" }
    is lazy(3), 'L3', 'a declared lazy';
    is sink(3), 'S3', 'a declared sink';
    is start(3), 'T3', 'a declared start';
    is quietly(3), 'Q3', 'a declared quietly';
}
{
    my &eager = { "V$_" };
    is eager(3), 'V3', 'a code variable';
}
class Named { method lazy(\x) { x } }
is Named.lazy(4), 4, 'a method';
