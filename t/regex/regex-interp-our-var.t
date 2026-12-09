use Test;

# An interpolated `$name` in a regex resolves an enclosing package's `our $name`
# the way a plain read of `$name` does, wherever the regex runs (TestML's
# `token block_marker { $block_marker }`).

plan 9;

grammar G {
    our $marker = '===';
    token marker { $marker }
    token header { <marker> ' ' \w+ }
}
ok G.subparse('===', :rule<marker>), 'a token reads its grammar\'s our scalar';
ok G.subparse('=== x', :rule<header>), 'through a subrule call too';

{
    $G::marker = '+++';
    ok G.subparse('+++', :rule<marker>), 'a later write to the our scalar is seen';
    nok G.subparse('===', :rule<marker>), 'and the old value no longer matches';
    $G::marker = '===';
}

class K {
    our $v = 'x';
    method direct { so 'x' ~~ /^ $v $/ }
    method stored { my $r = /^ $v $/; so 'x' ~~ $r }
}
ok K.direct, 'a method matches against its class\'s our scalar';
ok K.stored, 'a stored regex built in a method closes over it';

module M {
    our $w = 'y';
    our sub f { so 'y' ~~ /^ $w $/ }
}
ok M::f(), 'an our sub called from outside its module reads the module\'s our scalar';

{
    my $w = 'z';
    ok 'z' ~~ /^ $w $/, 'a lexical of the same name elsewhere is unaffected';
}

grammar G2 { our $q = 'a'; token t { { } $q } }
ok G2.subparse('a', :rule<t>), 'a match-time read after a code block';
