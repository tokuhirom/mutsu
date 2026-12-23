use Test;

# An unresolved bare word has no RakuAST tree: `.AST` compiles its string, as
# `EVAL` does, and both throw X::Undeclared::Symbols. A tree built by hand
# holds the name, and is refused when it is evaluated.

plan 4;

throws-like { Q|Foo|.AST }, X::Undeclared::Symbols, '.AST of a lone unresolved word',
    message => /'Foo used at line 1'/;
throws-like { Q|Foo|.EVAL }, X::Undeclared::Symbols, 'EVAL of it';

my $call = RakuAST::Call::Name.new(name => RakuAST::Name.from-identifier('Foo'));
is $call.name.canonicalize, 'Foo', 'a call node carries the word';
throws-like { $call.EVAL }, X::Undeclared::Symbols, 'EVAL of the node reports the undeclared name';
