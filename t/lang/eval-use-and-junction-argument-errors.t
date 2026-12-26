use Test;

plan 6;

# A `use` loads its module while the unit compiles, `need` and `require` do not
# add the role in rakudo.
throws-like 'use NoSuchModuleAnywhere', X::Comp, 'a missing module of a use in an EVAL';
throws-like 'use NoSuchModuleAnywhere', X::CompUnit::UnsatisfiedDependency, 'and its class';
nok (try { EVAL 'need NoSuchModuleAnywhere' }; $!) ~~ X::Comp, 'need';

# A junction no candidate takes is threaded, and the first value that no
# candidate takes is reported.
multi m(Int $x) { 1 }
multi m(Str $x) { 2 }
for any(1.5), 1.5 | 'a', 'a' | 1.5 -> Mu $junction {
    throws-like { m($junction) }, X::Multi::NoMatch, message => /'m(Rat:D)'/, "$junction.raku()";
}
