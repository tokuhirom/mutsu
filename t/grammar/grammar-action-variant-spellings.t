use Test;

plan 3;

# A proto candidate's action method is found under each spelling its
# declaration can use (`:sym<x>`, the `:<x>` shorthand, and `:sym«x»` for a
# value containing angle brackets).

grammar G {
    token TOP { <thing>+ }
    proto token thing {*}
    token thing:sym<a> { <sym> }
    token thing:<c> { 'c' }
    token thing:sym«<d>» { '<d>' }
}

class A {
    method TOP($/) { make $<thing>».made.join(',') }
    method thing:sym<a>($/) { make 'sym-a' }
    method thing:<c>($/) { make 'short-c' }
    method thing:sym«<d>»($/) { make 'angle-d' }
}

is G.parse('a', :actions(A)).made, 'sym-a', ':sym<a> action';
is G.parse('c', :actions(A)).made, 'short-c', 'shorthand action';
is G.parse('a<d>ca', :actions(A)).made, 'sym-a,angle-d,short-c,sym-a',
    'all spellings in one parse';
