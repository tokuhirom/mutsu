use v6;
use experimental :rakuast;
use Test;

plan 3;

my $source = Q|my token w(:$sep) { \w+ $sep \w+ }; / <w(:sep<->)> /|;
my $node = $source.AST.statements[*-1].expression;
ok $node.gist.contains('RakuAST::Regex::Assertion::Named::Args.new('),
    'the subrule keeps its named assertion and argument list';
ok $node.gist.contains('RakuAST::QuotedString.new('),
    'the angle colonpair value is a quoted string';

is EVAL(Q[grammar NC { token TOP { <w(:sep<->)> }; token w(:$sep) { \w+ $sep \w+ } }; so NC.parse("a-b")].AST),
    True, 'the grammar and subrule call round-trip through RakuAST';
