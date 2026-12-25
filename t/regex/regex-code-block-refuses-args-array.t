use Test;

# A code block in a regex takes no signature, so an `@_` in it is refused at
# compile time unless the code around has made it a variable (#24108).

plan 13;

sub refused($code, $name) {
    throws-like { EVAL $code }, X::Placeholder::Block, $name;
}

refused 'sub f { "a" ~~ / a { say @_ } / }', 'in a routine that does not read @_';
refused '"a" ~~ / a { say @_ } /', 'in the mainline';
refused '"a" ~~ / a <?{ @_ }> /', 'in an assertion';
refused '"a" ~~ / a <{ @_ }> /', 'in a block that gives a pattern';
refused 'my token t { a { say @_ } }', 'in a token';
refused 'grammar G { token TOP { a { say %_<x>; say @_ } } }', 'in the token of a grammar';

sub read-before { my $n = @_; my $got; "a" ~~ / a { $got = @_.elems } /; $got }
is read-before(1, 2), 2, 'a routine that has read its @_ shares it';

sub declared(*@_) { my $got; "a" ~~ / a { $got = @_.elems } /; $got }
is declared(1, 2, 3), 3, 'and so does one that declares it';

my $seen;
my token args(*@_) { a { $seen = @_.elems } }
ok "a" ~~ / <args(3, 4)> /, 'a token can declare it';
is $seen, 2, 'and its block reads it';

my @got;
"a" ~~ / a { @got = (1, 2).map({ @_.elems }) } /;
is-deeply @got, [1, 1], 'a closure in the block has its own';

sub in-pattern { "9" ~~ / @_ / }
is ~in-pattern(9), '9', 'an @_ in the pattern is an argument of the routine';

"a" ~~ / a { $seen = '@_' } /;
is $seen, '@_', 'the name in a string is text';
