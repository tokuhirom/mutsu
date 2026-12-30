use Test;

# A `:my` variable of a pattern named like a read-only parameter around it.
# Each expected text is what Rakudo prints.

plan 6;

{
    my sub t($n) { my token T { :my $n = 0; [ \d { $n++ } ]+ { make $n } };
    (("12" ~~ /<T>/)<T>.made, $n) };
    is (|t(5)).join(' '), '2 5', 'a token variable beside a parameter';
}

{
    my sub t(@n) { my grammar G { token TOP { :my @n; [ \d { @n.push(1) } ]+ { make @n.elems } } };
    (G.parse("12").made, @n) };
    is (|t([5])).join(' '), '2 5', 'an array variable beside a parameter';
}

{
    my sub t($n) { my grammar G { token TOP { :my Int $n = 0; <d>+ { make $n } };
    token d { \d } };
    (G.parse("12").made, $n) };
    is (|t(5)).join(' '), '0 5', 'a typed variable, written in a subrule';
}

{
    my @r; for 5 -> $n { my token T { :my $n = 0; [ \d { $n++ } ]+ { make $n } };
    @r.push(("12" ~~ /<T>/)<T>.made, $n) };
    is (|@r).join(' '), '2 5', 'a variable beside a loop parameter';
}

{
    my grammar G { token TOP { \d+ } };
    throws-like { G.parse(1, 2) }, X::AdHoc, message => /"Too many positionals passed; expected 2 arguments but got 3"/, 'a second text is refused';
}

{
    my grammar G { token TOP { \d+ } };
    throws-like { G.subparse(1, 2, 3) }, X::AdHoc, message => /"Too many positionals passed; expected 2 arguments but got 4"/, 'so is it by subparse';
}
