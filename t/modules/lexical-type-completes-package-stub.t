# A `my class` / `my role` completes a package-scoped stub of the same
# package: rakudo finds the stub in the lexical scope (an `our` type is
# installed there too), so the definition is that type (Build::Graph, #21778).
use Test;

plan 8;

class G {
    class F { ... }
    trusts F;
    method !gn($n) { "node $n" }
    method go { F.new(g => self).run }
    method name { F.^name }
    my class F { has $.g; method run { $!g!G::gn(1) } }
}
is G.new.go, 'node 1', 'the trust given to the stub applies to the my class';
is G.new.name, 'G::F', 'the my class is the package type';

class H {
    role P { ... }
    my role P { method m { 7 } }
    class C does P { }
    method c { C.new.m }
}
is H.new.c, 7, 'a my role completes a package role stub';

class Out does H::P { }
is Out.new.m, 7, 'the completed role is reachable by its package name';

# A stub named like a core type keeps naming the package's type in a type
# position before the `my` definition.
class K {
    role Variable { ... }
    has Variable %.v;
    my role Variable { }
    my class W does Variable { }
    method go { %!v<a> = W.new; %!v<a>.^name }
}
is K.new.go, 'K::W', 'a type position before the definition names the stubbed package role';

class F2 { ... }
my class F2 { method m { 42 } }
is F2.m, 42, 'a top-level my class completes a top-level stub';
is F2.^name, 'F2', 'and keeps its name';

# A type position in the same package names the class the my class completed.
class L {
    role V { ... }
    class S { ... }
    my role V { has S @.ss; method add($s) { @!ss.push: $s } }
    my class S does V { }
    method go { my $v = S.new; $v.add(S.new); $v.ss.elems }
}
is L.new.go, 1, 'a sibling my role\'s attribute type is the completed package class';
