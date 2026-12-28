use Test;

plan 5;

# `==` after a bracketed pattern is no assignment, whichever form it follows.
throws-like 's:g{a} == 3', Exception, message => /'Missing assignment operator'/, 's:g{...} ==';
throws-like 'ss{a} == 3', Exception, message => /'Missing assignment operator'/, 'ss{...} ==';

given 'foo  bar' -> $_ is copy {
    ss[foo bar] = 'c d';
    is $_, 'c  d', 'ss[...] = keeps the whitespace';
}
given 'abab' -> $_ is copy {
    s:g[b] = $/.uc;
    is $_, 'aBaB', 's:g[...] = evaluates the value for each match';
}

# An embedded comment between `<<` and `>>` may use any bracket pair.
is-deeply << a #`⟨z⟩ b #`{{ q } }} c >>, ('a', 'b', 'c'), 'comments in << >>';
