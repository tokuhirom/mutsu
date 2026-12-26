use Test;

# The operators of a declaration in a regex belong to its statement: `|`, `||`,
# `&` and `&&` there separate no branches.

plan 12;

my $seen;
ok 'a' ~~ / :my $x = 0 || 3; a { $seen = $x } /, '|| in a declaration';
is $seen, 3, 'its value';
ok 'a' ~~ / :my $x = True && 4; a { $seen = $x } /, '&& in a declaration';
is $seen, 4, 'its value';
ok 'a' ~~ / :my $x = 1 | 2; a { $seen = $x } /, '| in a declaration';
ok $seen == 2, 'its value is a Junction';
ok 'a' ~~ / b | :my $x = &abs; a { $seen = $x(-5) } /, '& of a code variable, in a branch';
is $seen, 5, 'its value';
is ('ab' ~~ / a :my $x = 1 && 2; b & a . /).Str, 'ab', 'a conjunction beside one';
is ('c' ~~ / :my $x = 1 || 2; a | c /).Str, 'c', 'an alternation beside one';
ok 'a' ~~ / [ :my $x = 0 || 6; a { $seen = $x } ] /, 'in a group';
is $seen, 6, 'its value';
