use v6;
use Test;

# A rule is a method: every one takes any named argument, and its code reads
# those that no parameter takes in `%_`.

plan 14;

my $seen;

{
    my grammar G {
        token TOP  { <part(:adverb)> }
        token part { { $seen = %_ } \w+ }
    }
    ok G.parse('abc'), 'a rule without a signature takes a named argument';
    is-deeply $seen, {:adverb}, '... and reads it in %_';
}

{
    my grammar G {
        token TOP       { <part(:d, :stray(3))> }
        token part(:$d) { <?{ $seen = %_; $d }> \w+ }
    }
    ok G.parse('abc'), 'a rule with a signature takes another name';
    is-deeply $seen, {:stray(3)}, '... which alone is in %_';
}

{
    my grammar G {
        token TOP      { <part(1, :stray)> }
        token part($x) { { $seen = $x } \w+ }
    }
    ok G.parse('abc'), 'a name beside a positional argument';
    is $seen, 1, '... leaves the positional alone';
}

{
    my grammar G {
        token TOP  { <part> }
        token part { { $seen = %_ } \w+ }
    }
    G.parse('abc');
    is-deeply $seen, {}, '%_ is empty without named arguments';
}

{
    my grammar G {
        token TOP { { $seen = %_ } \w+ }
    }
    G.parse('abc');
    is-deeply $seen, {}, '%_ of a start rule';
    G.parse('abc', args => \(:x));
    is-deeply $seen, {:x}, '%_ of a start rule with :args';
}

{
    my grammar G {
        token TOP       { <a(:p)> }
        token a         { <b(|%_)> }
        token b(:$p)    { { $seen = $p } \w+ }
    }
    ok G.parse('abc'), '%_ passed on to another rule';
    is-deeply $seen, True, '... as named arguments';
}

{
    my grammar G {
        token TOP { <a(:p)> }
        token a   { :my %h = %_; { $seen = %h } \w+ }
    }
    G.parse('abc');
    is-deeply $seen, {:p}, '%_ in a :my declaration';
}

{
    my token t { { $seen = %_ } \w+ }
    'abc' ~~ / <t(:z)> /;
    is-deeply $seen, {:z}, '%_ of a lexical token';
    'abc' ~~ &t;
    is-deeply $seen, {}, '%_ of a token matched as a value';
}
