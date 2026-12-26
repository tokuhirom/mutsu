use v6;
use Test;

# How a `my`/`our` token is declared as a term, and what the quotes of a `:sym`
# do to its name (#24695).

plan 19;

class A { my $r = my token x { a }; method r { $r } }
is A.can('x').elems, 0, 'a `my token` that is a term is no method of the class';
is A.r.name, 'x', '... and has its name';
ok 'a' ~~ A.r, '... and matches';

class B { my token x { a }; method m { so 'ba' ~~ /b <x>/ } }
is B.can('x').elems, 0, 'neither is one that is a statement';
is B.m, True, '... which the methods of the class call';

grammar O { our token x { a }; token y { <x> } }
is O.can('x').elems, 0, 'an `our token` is no method of the grammar';
is ~('a' ~~ &O::x), 'a', '... but its package has it';
is &O::x.name, 'x', '... under its name';
is ~('ba' ~~ /b <&O::x>/), 'ba', '... and a pattern can call it';
is ~O.parse('a', :rule<y>), 'a', "... as the grammar's own rules do";
dies-ok { O.parse('a', :rule<x>) }, '... but .parse cannot start at it';

sub f { return my token x { a } }
nok f() === f(), 'each run of the declaration gives a new regex';

is (my token s:sym«a» { <sym> }).name, 's:sym<a>', ':sym«a» names :sym<a>';
is (my token t:sym<<a>> { <sym> }).name, 't:sym<a>', 'so does :sym<<a>>';
is (my token s:sym«>» { '>' }).name, 's:sym«>»', 'a value with an angle bracket keeps «»';

grammar S {
    token v:sym<a> { a }
    token w:sym«b» { b }
    token one { <v:sym«a»> }
    token two { <w:sym<b>> }
    method m:sym<c>() { self.v-c }
    token v-c { c }
    token three { <m:sym<c>> }
}
is ~S.parse('a', :rule<one>), 'a', 'a call may quote the :sym in another way';
is ~S.parse('b', :rule<two>), 'b', '... than its declaration';
is ~S.parse('c', :rule<three>), 'c', 'a pattern calls a method with a long name';
is S.^lookup('w:sym<b>').name, 'w:sym<b>', 'the method is filed under the <> spelling';
