use Test;

# A rule that calls itself (here through a nested `<list>`) is matched through
# the eager all-ends path. Its action must still run when the nested call
# returns, before the enclosing rule's later subrules reduce, as rakudo does:
# Pod::Perl5::ToHTML reads an indent level that its `over`/`back` actions
# change, and the nested list's action ran only after the outer `back`.
plan 2;

grammar Nest {
    token TOP  { <list> }
    token list { <over> [ <item> | <list> ]* <back> }
    token over { '>' \n }
    token back { '<' \n }
    token item { '*' <[a..z]>+ \n }
}

class NestActions {
    has $.level = 0;
    has @.log;
    method TOP($/)  { make $<list>.made }
    method list($/) {
        @!log.push: "list at $!level";
        make "[$!level]" ~ $/.caps.map(*.value.made // '').join ~ "[/$!level]";
    }
    method over($/) { $!level++; @!log.push: "over $!level"; make '' }
    method back($/) { $!level--; @!log.push: "back $!level"; make '' }
    method item($/) { make "i$!level" }
}

my $actions = NestActions.new;
my $m = Nest.parse(">\n*a\n>\n*b\n<\n*c\n<\n", :$actions);
is $m.made, '[0]i1[1]i2[/1]i1[/0]', 'nested list action sees its own level';
is $actions.log.join(', '),
    'over 1, over 2, back 1, list at 1, back 0, list at 0',
    'the nested action runs before the outer back';
