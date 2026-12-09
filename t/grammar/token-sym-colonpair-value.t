use Test;

# An extended routine or rule name may end in a colon pair whose value is
# parenthesized (`:sym(NAWS)`) or absent (`term:none`); rakudo evaluates the
# value at compile time and spells it `<value>` in the canonical name (#20665).

plan 8;

constant NAWS = "naws";

class A {
    method x:sym(NAWS)($/) { "a" }
    method term:none ($/) { "b" }
    method y:foo("bar baz") { "c" }
    method z:n(42) { "d" }
    method w:a(1 + 2) { "e" }
    method v:flag(True) { "f" }
}

is A.^methods(:local).map(*.name).grep(none 'POPULATE').sort.join(' '),
    'term:none v:flag<True> w:a<3> x:sym<naws> y:foo<bar baz> z:n<42>',
    'a parenthesized colon-pair value names the method by its Str';
is A.new.^find_method('x:sym<naws>')(A.new, Nil), 'a',
    'the method is found under its canonical name';

grammar G {
    proto token t {*}
    token t:sym(NAWS) { <sym> }
    token t:sym<x> { <sym> }
}
is ~G.parse('naws', :rule<t>), 'naws', ':sym(CONST) is the proto candidate :sym<value>';
is ~G.parse('x', :rule<t>), 'x', 'an angle-quoted sibling candidate still matches';

class GA {
    method t:sym(NAWS)($/) { make 'via-constant' }
    method t:sym<x>($/) { make 'via-angle' }
}
is G.parse('naws', :rule<t>, :actions(GA)).made, 'via-constant',
    'the action method named by :sym(CONST) runs for its candidate';

sub term-name:none { 'plain' }
is ::('&term-name:none').name, 'term-name:none', 'a bare colon-pair adverb names a sub';

# A parenthesis that is a signature, not a known value, stays the signature.
class B { method bar:common ($x) { $x } }
is B.^find_method('bar:common')(B, 5), 5, 'a bare adverb followed by a spaced signature';
is B.^methods(:local).map(*.name).grep(none 'POPULATE').join(' '), 'bar:common',
    'the bare adverb names the method';
