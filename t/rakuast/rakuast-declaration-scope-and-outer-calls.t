use experimental :rakuast;
use Test;
use lib 't/lib';

# #24929, measured on rakudo 2026.12: `is-lexical` and `scope` of declarations,
# `resolution` of a name that resolves to nothing, and the tree of a call or a
# subscript on a type or a constant of the calling scope.

plan 47;

sub declaration(Str $source) { $source.AST.statements.head.expression }

for 'my $x' => True, 'our $x' => True, 'state $x' => True, 'my ($a, $b)' => True,
    'my \y = 1' => True, 'my constant C = 1' => True, 'constant C = 1' => False,
    'sub f { }' => True, 'our sub f { }' => True, 'sub { }' => False,
    'class Aa { }' => False, 'my class Ab { }' => True, 'role Ac { }' => False,
    'my package Ad { }' => True, 'enum Ae <a b>' => True, 'subset Af of Int' => True {
    is-deeply declaration(.key).is-lexical, .value, "is-lexical of '{.key}'";
}
{
    my $body = declaration('class Ba { has $.x; method m { }; my method n { } }');
    is-deeply $body.body.body.statement-list.statements.map(*.expression.is-lexical).List,
        (False, False, True), 'is-lexical in a class body';
}
nok RakuAST::ParameterTarget::Var.^can('is-lexical'), 'a parameter target has no is-lexical';

sub resolution-of(Str $source) { $source.AST.statements.tail.expression.resolution }

my $outer = 1;
role R[::T] { method of-type { T.^name } }
class K { method CALL-ME($x) { "called $x" } }
class O { our constant c = -> $x = 0 { "c$x" }; our class J { }; our role I[$x] { method x { $x } }; our sub f { 42 } }

for '$outer'                  => ('RakuAST::Declaration::External', True, 'my'),
    'K'                       => ('RakuAST::Declaration::External', True, 'my'),
    'O::c'                    => ('RakuAST::Declaration::ResolvedConstant', False, 'package'),
    'Bool::True'              => ('RakuAST::Declaration::ResolvedConstant', False, 'package'),
    'enum A <aa ab>; aa'      => ('RakuAST::VarDeclaration::Implicit::EnumValue', False, 'our'),
    'my enum B <ba bb>; ba'   => ('RakuAST::VarDeclaration::Implicit::EnumValue', True, 'my'),
    'my \y = 1; y'            => ('RakuAST::VarDeclaration::Term', True, 'my'),
    'my class D { }; D'       => ('RakuAST::Declaration::LexicalPackage', 'dies', 'dies') {
    my $resolution = resolution-of(.key);
    is-deeply ($resolution.^name, (try $resolution.is-lexical) // 'dies', (try $resolution.scope) // 'dies'),
        .value, "what '{.key}' resolves to";
}
throws-like { resolution-of('my class D { }; D').is-lexical }, X::AdHoc,
    message => /'default-scope is not implemented on RakuAST::Declaration::LexicalPackage'/,
    'the scope of a package lookup';
{
    my @found;
    my sub visit($node) {
        @found.push: $node.resolution.^name if $node ~~ RakuAST::Term::Name && $node.is-resolved;
        $node.visit-children(&visit);
    }
    visit 'sub f(\z) { z }'.AST;
    is @found.join(','), 'RakuAST::ParameterTarget::Term', 'a sigilless parameter';
}

for '$*x' => 'This element has not been resolved. Type: RakuAST::Var::Dynamic',
    'Foo::Bar()' => 'This element has not been resolved. Type: RakuAST::Call::Name' {
    throws-like { resolution-of(.key) }, X::AdHoc, message => .value, "'{.key}' has no resolution";
}
throws-like { RakuAST::Type::Simple.new(RakuAST::Name.from-identifier('Int')).resolution }, X::AdHoc,
    message => "'Int' has not been resolved. Type: RakuAST::Type::Simple", 'a type built by hand';

sub shape(Str $source) {
    my $tree = declaration($source);
    ($tree.^name.subst('RakuAST::'),
        $tree ~~ RakuAST::ApplyPostfix
            ?? ($tree.operand.^name, $tree.postfix.^name).map(*.subst('RakuAST::')).Slip
            !! Empty).join(' ')
}
is shape('R[Int]'), 'Type::Parameterized', 'R[Int]';
is shape('O::I[1, 2]'), 'Type::Parameterized', 'O::I[1, 2]';
is declaration('O::I[1, 2]').args.args.elems, 2, 'its arguments';
is shape('R[Int].new'), 'ApplyPostfix Type::Parameterized Call::Method', 'R[Int].new';
is shape('R[Int]()'), 'Type::Coercion', 'R[Int]()';
is shape('K()'), 'Type::Coercion', 'K()';
is shape('K(Int)'), 'Type::Coercion', 'K(Int)';
is shape('K(1)'), 'ApplyPostfix Term::Name Call::Term', 'K(1)';
is shape('O::J(1)'), 'ApplyPostfix Type::Simple Call::Term', 'O::J(1)';
is shape('O::c()'), 'ApplyPostfix Term::Name Call::Term', 'O::c()';
is shape('O::f()'), 'Call::Name', 'a routine is still called by name';
is EVAL('{ use RebindOuterLexicalUnitModule; RebindOuterLexicalUnitModule::unit-current() }'.AST), 2,
    'so is one of a module that a block uses';

is EVAL('R[Int].new.of-type'.AST), 'Int', 'R[Int] runs';
is EVAL('O::I[7].new.x'.AST), 7, 'O::I[7] runs';
is EVAL('O::c(3)'.AST), 'c3', 'O::c(3) runs';
is EVAL('K(3)'.AST), 'called 3', 'K(3) runs';
