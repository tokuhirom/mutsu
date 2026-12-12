use experimental :rakuast;
use MONKEY-SEE-NO-EVAL;
use Test;

plan 7;

my $source = q:to/PROGRAM/;
    my @trace;
    multi sub trait_mod:<is>(Mu:U $g, :$decorate!) {
        @trace.push($decorate);
        $g.^add_method('label', my method () { $decorate });
    }
    multi sub trait_mod:<is>(Mu:U $g, :$enabled!) {
        @trace.push($enabled ?? 'enabled' !! 'disabled');
    }
    grammar Decorated is decorate(7) is enabled {
        token TOP { 'x' }
    }
    (Decorated.label, @trace.join(','))
    PROGRAM

my $ast = $source.AST;
my $grammar = $ast.statements[3].expression;
isa-ok $grammar, RakuAST::Grammar, 'the declaration is a grammar node';
isa-ok $grammar.traits[0], RakuAST::Trait::Is, 'the custom trait is a named Trait::Is';
is $grammar.traits[0].name.canonicalize, 'decorate', 'the first trait retains its name';
isa-ok $grammar.traits[0].argument, RakuAST::Circumfix::Parentheses,
    'the argument retains its parentheses';
is $grammar.traits[1].name.canonicalize, 'enabled', 'the next trait retains its name';
nok $grammar.traits[1].argument.defined, 'the argumentless trait has no argument';
is-deeply EVAL($ast), (7, '7,enabled'), 'lowering applies each trait once in source order';
