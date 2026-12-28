use v6;
use Test;

# A `my class` or `my grammar` that code ahead of its declaration uses is the
# one of the first entry into its scope, with the variables of that entry.

plan 11;

{
    sub entered($w) {
        my $x = made();
        my class C { method m { $w } }
        sub made { C.new.m }
        $x
    }
    is entered(8), 8, 'a method reads the variable of the first entry';
    is entered(9), 8, '... also when the scope is entered again';
}

{
    sub entered($w) {
        my $x = made();
        my class C { method m { $w } }
        sub made { C.new.m }
        $x ~ C.new.m
    }
    is entered(8), '88', 'the declaration keeps the variable of its entry';
    is entered(9), '89', '... and takes the one of a later entry in its place';
}

{
    sub entered($w) {
        my $x = made();
        my class C { has $.a = $w }
        sub made { C.new.a }
        $x
    }
    is entered(8), 8, 'the default of an attribute reads it too';
    is entered(9), 8, '... also when the scope is entered again';
}

{
    sub entered($w) {
        my $x = made();
        my grammar G {
            token TOP { <a> }
            token a { a+ }
        }
        sub made { G.parse('aa') }
        ~$x ~ G.parse('a')
    }
    is entered(8), 'aaa', 'the rules of a grammar';
    is entered(9), 'aaa', '... also when the scope is entered again';
}

{
    my $x = made();
    my grammar G {
        proto token t {*}
        token t:sym<a> { a }
        token t:sym<b> { b }
        token TOP { <t>+ }
    }
    sub made { G.parse('ab') }
    is ~$x, 'ab', 'the candidates of a proto token';
}

{
    sub entered($w) {
        my $x = made();
        my grammar G { token TOP { $w } }
        sub made { G.parse('8') }
        $x.defined
    }
    ok entered(8), 'a rule reads the variable of the first entry';
    ok entered(9), '... also when the scope is entered again';
}
