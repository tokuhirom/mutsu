use Test;

# `@(...)`, `%(...)` and `&(...)` hold a statement sequence, as `$(...)` does,
# and a contextualizer may follow another (`@$(1, 2)`) (#24063).
# This file passes under both mutsu and raku.

plan 24;

# The value of the last statement; the ones before it run.
is-deeply @(1; 2), @(2), '@(1; 2) is a list of the last statement';
is-deeply @(1, 2; 3, 4), (3, 4), 'a list as the last statement';
is-deeply %(1; b => 2), {b => 2}, '%(1; b => 2) takes the last statement';
is-deeply @(my $x = 3; $x, 4), (3, 4), 'a declaration in front';
is-deeply @(my @b = 1, 2; @b.map(* + 1)).List, (2, 3), 'a method call on what was declared';
my $ran = 0;
is-deeply @($ran++; 7, 8), (7, 8), 'the value';
is $ran, 1, 'and the statement in front ran once';

# Control statements and modifiers.
is-deeply @(if 1 { 2, 3 }).List, (2, 3), 'an `if` in @(...)';
is-deeply @(for 1, 2 { $_ * 2 }).List, (2, 4), 'a `for` in @(...)';
is-deeply @(1 if 1).List, (1,), 'a statement modifier in @(...)';

# The container of an array behind the last statement.
my @a = 1, 2;
@(5; @a).push(3);
is-deeply @a, [1, 2, 3], '@(5; @a) is @a itself';
$_++ for @(5; @a);
is-deeply @a, [2, 3, 4], 'and iterates its elements';

# In a string, and as an argument.
is "$(1; 2)", '2', '$(1; 2) in a string';
is "a@(1; 2)[]b", 'a2b', '@(1; 2)[] in a string';
sub count(*@x) { @x.elems }
is count(@(1; 2, 3)), 2, 'an argument';
sub leave() { @(return 5; 3) }
is leave(), 5, '`return` in front leaves the routine';

# Stacked.
is-deeply @$(1, 2), (1, 2), '@$(1, 2)';
is-deeply @$[1, 2], [1, 2], '@$[1, 2]';
is-deeply @%(a => 1), (a => 1,), '@%(a => 1)';
is-deeply %$(a => 1), {a => 1}, '%$(a => 1)';
my $seen = 0;
$seen++ for @$(2, 3);
is $seen, 2, 'a `for` over @$(...) sees both elements';

# The syntax tree and back.
is-deeply EVAL('@(4; 1, 2)'.AST), (1, 2), '@(4; 1, 2) through the syntax tree';
is-deeply EVAL('@$(1, 2)'.AST), (1, 2), '@$(1, 2) through the syntax tree';
is-deeply EVAL('%(1; a => 2)'.AST), {a => 2}, '%(1; a => 2) through the syntax tree';
