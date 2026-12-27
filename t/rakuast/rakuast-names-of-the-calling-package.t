use v6;
use Test;

# Names of the scope that calls `.AST`, and names reached through a package
# (#24929). Measured on Rakudo 2026.12.

plan 22;

sub term(Str $code) { $code.AST.statements.tail.expression }

my class O {
    class I { class J { } }
    constant c = 3;
    enum F <a b>;
    subset S of Int;
}
class G { class I { } }

for 'O::I', 'O::I::J', 'O::S', 'G::I' -> $name {
    given term($name) {
        isa-ok $_, RakuAST::Type::Simple, "$name of the calling scope is a type";
        is .resolution.compile-time-value.^name, $name, '... and resolves to it';
    }
}
for 'O::c', 'O::a', 'O::F::a' -> $name {
    given term($name) {
        isa-ok $_, RakuAST::Term::Name, "$name is a term";
        isa-ok .resolution, RakuAST::Declaration::ResolvedConstant, '... with a resolution';
    }
}
isa-ok term('O'), RakuAST::Term::Name, 'the class itself is a term';
isa-ok term('O::Nope'), RakuAST::Call::Name, 'an unknown member is a call';
is EVAL('O::c + 1'.AST), 4, 'the tree of a constant runs';
is EVAL('my O::I $x; $x.^name'.AST), 'O::I', 'the tree of a declaration runs';

isa-ok term('class C { }; C::<x>').operand.resolution,
    RakuAST::Declaration::LexicalPackage, 'the stash C:: resolves to the package';
is term('class C2 { class D { } }; C2::D::<x>').operand.resolution.compile-time-value.^name,
    'C2::D', '... C2::D:: to the nested one';
isa-ok term('Int::<x>').operand.resolution,
    RakuAST::Declaration::External::Setting, '... Int:: to the type of the setting';

is term('module M { subset S of Int }; M::S').resolution.compile-time-value.^name,
    'M::S', 'a subset in a module has its full name';
