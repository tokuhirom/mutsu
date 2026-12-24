use v6;
use MONKEY-SEE-NO-EVAL;
use experimental :rakuast;
use Test;

# :ii, :ss and :mm shape a replacement, so a match refuses them, also when the
# source is only turned into a tree; a substitution keeps them.

plan 8;

for <ii ss mm samecase samespace> -> $adverb {
    throws-like { "m:$adverb/a b/".AST }, X::Syntax::Regex::Adverb,
        "m:$adverb", :$adverb, construct => 'm';
}

my $node = Q|S:ii/hello/world/|.AST.statements.head.expression;
isa-ok $node, RakuAST::Substitution, 'S:ii is a Substitution';
is $node.adverbs.map(*.key).join(','), 'ii', 'which keeps its adverb';

is EVAL(Q|"Hello hello" ~~ m:g:i/hello/; $/.elems|.AST), 2,
    'm:g:i still matches';
