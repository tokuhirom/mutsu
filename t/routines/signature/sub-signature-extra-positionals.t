use Test;

# A sub-signature with no parameter for a positional part refuses it.

plan 4;

subtest 'only named parameters' => {
    sub f((:$k)) { $k }
    throws-like { f((1, 2)) }, Exception, 'a List', message => /'expected 0 arguments but got 2'/;
    throws-like { f([1,]) }, Exception, 'an Array', message => /'expected 0 arguments but got 1'/;
    throws-like { f(\(2, :k(1))) }, Exception, 'a Capture', message => /'Too many positionals'/;
    is f((k => 5,)), 5, 'a pair in a list is a named part';
    is f({ k => 5 }), 5, 'a hash has named parts only';
    nok f(()).defined, 'an empty list';
}

subtest 'a slurpy hash takes no positional part' => {
    sub f((:$k, *%rest)) { $k }
    throws-like { f((1, 2)) }, Exception, 'a List', message => /'Too many positionals'/;
    sub g((:$k, *@rest)) { @rest.elems }
    is g((1, 2)), 2, 'a slurpy array does';
    multi m((:$k, *%)) { 'named' }
    multi m($x) { 'any' }
    is m((1, 2)), 'any', 'the candidate does not match';
    is m({ k => 1 }), 'named', 'and does for a hash';
}

subtest 'a list has no named part of its own' => {
    sub f((:$elems, *@)) { $elems }
    nok f([1, 2]).defined, 'a method of the list is none';
}

subtest 'the result of a grammar' => {
    my grammar G { token TOP { <a> (b) }; token a { a } }
    sub f((:$a)) { ~$a }
    sub g(($x, :$a)) { "$x $a" }
    throws-like { f(G.parse('ab')) }, Exception, 'a positional capture', message => /'Too many positionals'/;
    is g(G.parse('ab')), 'b a', 'takes its captures apart';
}
