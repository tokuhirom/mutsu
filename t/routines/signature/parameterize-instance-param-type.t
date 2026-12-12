use Test;

# A parameter typed `C[T]` where `C.^parameterize` returns an instance rather
# than a type object: rakudo makes the parameter `C $x where VALUE`, so
# `.type` is the value's `.WHAT`, the value is the first `.constraint_list`
# entry, and binding checks the nominal type, then smartmatches the value
# (#20664, JSONHound's `Either[Short, Long]`).

plan 14;

class Either {
    has @.either-types;
    method ACCEPTS($t) { $t ~~ any(@!either-types) }
    method ^parameterize($, *@t) { Either.new(:either-types(@t)) }
    method ^accepts_type(|c) { c[1].DEFINITE }
}
BEGIN Metamodel::Primitives.configure_type_checking(Either, (Either, Any, Mu), :call_accepts);

class Plain {
    has @.types;
    method ACCEPTS($t) { $t ~~ any(@!types) }
    method ^parameterize($, *@t) { Plain.new(:types(@t)) }
}

my subset Short of Int where * < 10;

my &f = -> Either[Short, Str] $day { "got $day" };
my $p = &f.signature.params[0];
is $p.type.^name, 'Either', 'a block parameter: .type is the value\'s .WHAT';
is $p.constraint_list.elems, 1, 'the value is a post-constraint';
isa-ok $p.constraint_list[0], Either, 'constraint_list holds the parameterized value';
is-deeply $p.constraint_list[0].either-types, [Short, Str], 'with its type arguments';
is $p.raku, 'Either $day where { ... }', '.raku renders the value as a where clause';
is f(3), 'got 3', 'a value the post-constraint accepts binds';
is f('x'), 'got x', 'so does one matching the other alternative';
throws-like { f(42) }, X::TypeCheck::Binding::Parameter, 'one it refuses does not';

sub g(Either[Short, Str] $x) { "g $x" }
is &g.signature.params[0].type.^name, 'Either', 'a sub parameter: .type';
isa-ok &g.signature.params[0].constraint_list[0], Either, 'a sub parameter: constraint_list';
my &gg = &g;
is gg(4), 'g 4', 'a sub parameter binds through the value';
throws-like { gg(4.5) }, X::TypeCheck::Binding::Parameter, 'and refuses what it refuses';

my &h = -> Plain[Int] $x { "h $x" };
is &h.signature.params[0].type.^name, 'Plain', 'a class without :call_accepts: .type';
throws-like { h(42) }, X::TypeCheck::Binding::Parameter,
    'the nominal type check comes first (Int is no Plain)';
