use Test;

# `:my$x` in a regex needs no blank between the declarator and the variable,
# as `my$x` in code needs none (#23635).

plan 9;

is ("a1" ~~ / :my$x = 3; a /).Str, 'a', '`:my$x` is a declaration';
is ("a1" ~~ / :my$y; a /).Str, 'a', 'without an initializer too';
is ("aa" ~~ / :my$z = 'a'; $z $z /).Str, 'aa', 'and the variable is read';

my $seen;
ok "b2" ~~ / :my@l = 1, 2; b { $seen = @l.elems } /, '`:my@l`';
is $seen, 2, 'holds a list';
ok "b2" ~~ / :my%h = k => 7; b { $seen = %h<k> } /, '`:my%h`';
is $seen, 7, 'holds a hash';

grammar G {
    token TOP { :my$*depth = 4; <inner> }
    token inner { x { $seen = $*depth } }
}
ok G.parse('x'), 'a dynamic variable in a token';
is $seen, 4, 'is seen by the rules it calls';
