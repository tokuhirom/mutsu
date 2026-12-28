use Test;

# A module has no `isa` metamethod of its own; the question fails.
plan 4;

module M { our class M is Int { } }
package P { }
throws-like { M.^isa(Int) }, X::Multi::NoMatch, message => /'Metamodel::ModuleHOW:D: M:U, Int:U'/, 'module';
throws-like { P.^isa(Int) }, X::Multi::NoMatch, message => /'Metamodel::PackageHOW:D: P:U, Int:U'/, 'package';
nok (try M.^isa(Any)), 'under a try';
ok M::M.^isa(Int), 'the class of the same name in it';
