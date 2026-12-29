use v6.e.PREVIEW;
use experimental :rakuast;
use Test;

# A RakuAST node read out of an attribute is the node that was put in, however
# often it is read (Red keeps a set of the nodes it has seen).

plan 9;

my $ast = '1 + 2'.AST;
my $node = $ast.statements[0].expression.infix;

my class Plain { has Mu $.subject; method same($n) { $!subject === $n } }
my class OwnNode is RakuAST::Node { has Mu $.subject }

for Plain, OwnNode -> \type {
    my $holder = type.new(subject => $node);
    ok $holder.subject === $node, "{type.^name}: the first read";
    ok $holder.subject === $node, '... the second read';
    ok $holder.subject.WHICH eq $holder.subject.WHICH, '... and the reads among themselves';
}
my $holder = Plain.new(subject => $node);
ok $holder.same($node), 'a read of the attribute variable';
$holder.subject;
ok $holder.same($node), '... after a read through the accessor';
my @kept = $holder.subject;
ok @kept[0] === $node, 'an array element';
