use Test;

# A failed `.subparse` is an instance of the invoked grammar (a Grammar is a
# Match subclass), defined but false, and keeps the parse's :actions. From
# Supply::Folds, whose `parse-payload` multis are `--> Grammar:D` and fold
# `$acc.subparse(...)` results.

plan 9;

grammar G { token TOP { a+ } }
class A { method TOP($/) { make 'made' } }

my $m = G.subparse('x', actions => A.new);
is $m.WHAT.^name, 'G', 'a failed subparse is a G';
ok $m.defined, 'it is defined';
nok $m.Bool, 'it is false';
isa-ok $m.actions, A, 'it keeps :actions';
is $m.gist, '#<failed match>', 'it gists as a failed match';
is $m.orig, 'x', 'it keeps .orig';

sub f(--> G:D) { G.subparse('x') }
lives-ok { f() }, 'a failed subparse passes a --> G:D return check';

my $next = $m.subparse('aa', actions => $m.actions);
ok $next.Bool, 'a subparse continued from a failed one can succeed';
is $next.made, 'made', 'and runs the carried actions';
