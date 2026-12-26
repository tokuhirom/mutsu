use Test;

# https://github.com/tokuhirom/mutsu/issues/24596
# The `my regex` of a routine or block is seen by the regexes written in it,
# not by those of a routine that is called from it.

plan 21;

sub unseen { "a" ~~ /<g>/ }
sub calls-unseen { my regex g { a }; unseen() }
throws-like { calls-unseen() }, X::Method::NotFound, method => 'g', 'a called sub';

my &closure = -> $x { "a" ~~ /<g>/ };
throws-like { my regex g { a }; "x".&closure }, X::Method::NotFound, method => 'g', 'a called closure';

sub takes(&h) { "a" ~~ /<h>/ }
throws-like { my regex h { a }; takes(&h) }, X::Method::NotFound, method => 'h',
    'a parameter &h is no rule <h> of the callee';

multi picks(Str $x where /<g>/) { 1 }
multi picks($x) { 2 }
throws-like { my regex g { a }; picks("a") }, X::Method::NotFound, method => 'g', 'a where clause';

{
    my $pattern = "<g>";
    throws-like { my regex g { a }; "a" ~~ /<$pattern>/ }, X::Method::NotFound, method => 'g',
        'the text of an interpolated pattern';
}

{
    my regex g { a };
    is ~("ab" ~~ /<g>/), "a", 'the scope itself';
    my &wrapped = { ~("ba" ~~ /<g>/) };
    my $calls = 0;
    &g.wrap(-> |c { $calls++; callsame });
    is wrapped(), "a", 'a wrapped rule';
    is $calls, 2, '... whose wrapper runs at each position';
}

{
    my regex g { a };
    sub named { ~("ba" ~~ /<g>/) }
    is named(), "a", 'a named sub of the block';
    is { named() }(), "a", '... called from a closure';
}

{
    role Plain { }
    my regex g { a };
    &g does Plain;
    is ~("ba" ~~ /<g>/), "a", 'a rule with a role mixed in';
}

{
    my regex first { <&second> };
    my regex second { b };
    is ~("ab" ~~ /<first>/), "b", '<&name> reaches a rule declared further down';
}

my regex outer { b }
sub reads-outer { ~("ab" ~~ /<outer>/) }
{
    my regex outer { a };
    is reads-outer(), "b", 'a sub keeps the outer rule while the block hides it';
    is ~("ab" ~~ /<outer>/), "a", '... and the block has its own';
    is &outer.raku, 'regex outer { a }', '... and its own &outer';
}
is ~("ab" ~~ /<outer>/), "b", 'the outer rule after the block';

# Every way of calling a rule reaches the block's own.
{
    my token x { b }
    is ~("ab" ~~ /<::x>/), "b", '<::x>';
    my $match = "ab" ~~ /<y=x>/;
    is ~$match<y>, "b", '<y=x> captures as y';
    is ~$match<x>, "b", '... and as x';
    is ~("ab" ~~ /a @( /<x>/ )/), "ab", 'a regex in @( )';
    is ~("ab" ~~ /a $( /<x>/ )/), "ab", 'a regex in $( )';
}
