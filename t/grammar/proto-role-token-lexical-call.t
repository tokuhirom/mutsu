use lib 't/lib-grammar-proto-lexical-capture';
use Child;
use Test;

# Lingua::NumericWordForms defines a proto token in one role, a candidate
# and its private helper in another module, then mixes the role into a grammar.
plan 2;

grammar G { token TOP { <word> } }
my $parser = G but Child::ProtoWord;
is $parser.parse('hi').Str, 'hi', 'the candidate can call its module lexical';
is $parser.parse('bye'), Nil, 'the lexical predicate can reject a candidate';
