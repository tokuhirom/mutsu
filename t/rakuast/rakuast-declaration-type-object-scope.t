use Test;
plan 13;

for RakuAST::Declaration::External, RakuAST::VarDeclaration::Simple,
    RakuAST::Declaration::ResolvedConstant -> $type {
    for <scope is-lexical> -> $method {
        throws-like { $type."$method"() }, X::AdHoc,
            message => "Cannot look up attributes in a {$type.^name} type object. Did you forget a '.new'?",
            "{$type.^name}.$method requires an instance";
    }
}
throws-like { RakuAST::IntLiteral.is-lexical }, X::Method::NotFound,
    'a non-declaration has no such method';

class K {}
role R[::T] {}
for 'K[0]', 'K[Int]', 'K[]' -> $source {
    throws-like { $source.AST }, X::NotParametric,
        message => 'K cannot be parameterized', $source;
}
lives-ok { 'K.[0]'.AST }, 'a dotted index is an element access';
lives-ok { 'R[Int]'.AST }, 'a role takes parameters';
lives-ok { 'my role K[::T] {}; K[Int]'.AST }, 'a role in the string shadows the outer class';
