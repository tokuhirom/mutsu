use Test;

# Where the error of a regex is reported (#24595).

for Q[/a |/]      => '/a |',
    Q[/a | | b/]  => '/a | ',
    Q[/(a |) b/]  => '/(a |',
    Q[/b a++/]    => '/b a++',
    Q[/*/]        => '/*',
    Q[/ab \q c/]  => '/ab \\',
    Q[/:foo a/]   => '/:foo' {
    my $error;
    { EVAL .key; CATCH { default { $error = $_ } } }
    is $error.pre.lines.tail, .value, "the place of the error in {.key}";
}

# A `|` may open the branch after a `||`.
is ~('b' ~~ /a || | b/), 'b', '|| and | with a blank between them';
is ~('ab' ~~ /x || | a | ab/), 'ab', '... opens an alternation of the longest token';
is ~('b' ~~ /[a || | b]/), 'b', '... in a group';
is ~('ab' ~~ /a | ab || abc/), 'ab', '| binds tighter than ||';

# Under `:s` the blank before a separator is significant, as before any atom.
is ~('a b' ~~ /:s a | c/), 'a ', ':s, before |';
is ~('a b' ~~ /:s c || a /), 'a ', ':s, at the end of the last branch';
is ~('a b' ~~ /:s a|c/), 'a', ':s, no blank';
nok 'a b' ~~ /:s a & ./, ':s, before &';

done-testing;
