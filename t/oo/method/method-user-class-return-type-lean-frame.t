use Test;

# A method with a user class return type (`--> Node`) checks what it returns
# on every call, also once its call site has settled on a plan.

plan 11;

class Other { }
class SubNode { ... }
class Node {
    has $.v;
    method me(--> Node) { self }
    method other(--> Node) { Other.new }
    method sub(--> Node) { SubNode.new(v => $!v) }
    method type(--> Node) { Node }
    method none(--> Node) { Nil }
    method fails(--> Node) { fail "nope" }
    method num(--> Node) { $!v }
}
class SubNode is Node { }

my $n = Node.new(v => 3);
is (^10).map({ $n.me.v }).unique.join, '3', 'instance of the class, repeated at one call site';
ok $n.me === $n, 'the instance itself comes back';
throws-like { $n.other }, X::TypeCheck::Return, 'another class dies';
my $fails = 0;
for ^5 { try { $n.other; CATCH { default { $fails++ } } } }
is $fails, 5, 'the check holds on every call from a warmed site';
my $nfails = 0;
for ^5 { try { $n.num; CATCH { default { $nfails++ } } } }
is $nfails, 5, 'an Int returned from --> Node dies on every call';
for ^5 { $n.sub }
isa-ok $n.sub, SubNode, 'a subclass instance passes';
is $n.sub.v, 3, 'the subclass instance is returned intact';
for ^5 { $n.type }
ok $n.type === Node, 'the type object passes';
for ^5 { $n.none }
is $n.none, Nil, 'Nil passes a class return type';
nok $n.fails.defined, 'a Failure passes the return check';
is SubNode.new(v => 7).me.v, 7, 'an inherited method returns a subclass invocant';
