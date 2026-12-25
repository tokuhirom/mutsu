use Test;

# `$` before another sigiled term contextualizes it in a string, too, and a `$`
# that names nothing is refused in every interpolating quote (#24318).

plan 35;

my $x = [3, 4];
my @a = 1, 2;
my %h = a => 1;
sub foo { 7 }

is "$@a", '1 2', '$@a';
is "a$@a: b $%h<a> z", 'a1 2: b 1 z', 'text around $@a and $%h<a>';
is "$%h", "a\t1", '$%h';
is "$$x", '3 4', '$$x';
is "$$$x", '3 4', '$$$x';
is "US$$x[0]", 'US3', '$$x[0]';
is "$@a[1]", '2', '$@a[1]';
is "$@a.elems()", '2', '$@a.elems()';
is "$@a.join", '1 2.join', 'a method without parentheses is text';
is "$&foo()", '7', '$&foo()';
is "@$@a", '@1 2', 'an @ before $@a is text';
is "$@(1, 2)", '1 2', '$@(...)';
is "$%(a => 1)", "a\t1", '$%(...)';
is "$$(3)", '3', '$$(...)';
is "$[1, 2]", '1 2', '$[...]';
is qq{$@a}, '1 2', 'qq{}';
is-deeply qqw{$@a x}, ('1', '2', 'x'), 'qqw{}';
is qq:to/END/, "1 2 3 4\n", 'a heredoc';
    $@a $$x
    END
{
    our $pkg = 5;
    is "$::pkg", '5', '$::name';
}
is "$::('x')", '3 4', '$::(...)';
is "$::('x')[0]", '3', '$::(...) with a subscript';
is '$@a', '$' ~ '@a', 'single quotes do not interpolate';

for '"cost $%"', '"$@"', '"$&"', '"$@-"', '"a$"', 'qq{a$ }', 'qqw{a$ b}', '<<a$ b>>',
    'q:s{a$ b}', "qq:to/E/;\na \$ b\nE\n" -> $code {
    throws-like $code, X::Backslash::NonVariableDollar, "refused: $code.lines()[0]";
}
throws-like '"$$"', X::Syntax::Perl5Var, '$$ is the PID variable of Perl 5';
throws-like '"a$@nope"', X::Undeclared, 'an undeclared array';
is Q:c{a$}, 'a$', 'Q:c does not interpolate scalars';
