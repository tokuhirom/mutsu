# The names in a heredoc body written after its block

The body of a heredoc is written below its line, but its code runs where the
heredoc starts. When a block closes on that line, a name in the body can mean
something else in the two places, and `my` variables were already refused for
it. Now classes and other types, constants, sigilless variables, routines,
operators, packages and the parameters of roles and routines are checked the
same way:

```raku
sub f() { my class K { }; qq:to/END/ }
    { K.new }
    END
```

raises `X::Syntax::Heredoc::HiddenName`, and `X::Syntax::Heredoc::AmbiguousName`
if there is another `K` outside. A placeholder such as `$^a` in such a body is
an error too, since no block is left to take it as a parameter.

A variable the body declares itself (`{ my $x = 3; $x }`) is no longer mistaken
for one of the closed block, and the body follows the pragmas, the operators and
the package of the place where the heredoc starts (#24965).
