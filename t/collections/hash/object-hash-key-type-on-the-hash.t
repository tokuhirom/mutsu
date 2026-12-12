use Test;

# An object hash's key type is a fact of the hash itself, not of a record
# kept under the variable's name (#21148, ADR-0097 slice 2): it survives
# reassignment, reaches every closure and sub that sees the hash, and a
# routine's own same-named hash keeps its own. Every expectation was checked
# against rakudo 2026.11.

plan 13;

sub key-types(%h) { %h.keys.map({ .^name }).sort.unique.join(',') }

my %h{Int};
%h{1} = 2;
%h = (3 => 4);
is key-types(%h), 'Int', 'a reassigned object hash keeps its key type';
is %h.WHAT.^name, 'Hash[Any,Int]', 'and its parameterized type';

sub hoisted() { %h{5} = 1; key-types(%h) }
is hoisted(), 'Int', 'a hoisted sub stores into the hash by its key type';

my %seen{Int};
%seen{1} = 1;
sub own($k) { my %seen{Str}; %seen{$k} = 1; %seen.WHAT.^name }
is own('k'), 'Hash[Any,Str]', "a routine's own same-named hash has its own key type";
my &store = { %seen{2} = 1 };
store();
is key-types(%seen), 'Int', "the caller's hash keeps its key type";
nok (try { %seen{'s'} = 1; True }), 'and still rejects a key of another type';

sub fresh() { my %f{Int}; my $c = { %f{7} = 1 }; $c(); key-types(%f) }
is fresh(), 'Int', 'a closure over a routine-local object hash';
is fresh(), 'Int', 'the same routine called again';

my @seen;
for ^2 { my %l{Int}; %l{4} = 1; @seen.push: key-types(%l) }
is @seen.join(' '), 'Int Int', 'a loop body re-declares the hash each time';

class C { my %s{Int}; method m { %s{3} = 1; key-types(%s) } }
is C.m, 'Int', "a class body's object hash, stored into by a method";

my %s{Str;Int};
%s{'a';1} = 5;
%s = (('b', 2) => 6,);
is %s.WHAT.^name, 'Hash[Any,(Str,Int)]', 'a reassigned shaped hash stays shaped';

sub param(%x) { %x{9} = 1 }
my %q{Int};
param(%q);
is key-types(%q), 'Int', 'a store through a parameter keys by the argument hash';

my %allo{Any} = Int, IntStr;
sub allo(\v) { %allo{v.WHAT}.^name }
is allo(1), 'IntStr', 'an initialized object hash a hoisted sub reads keeps type-object keys';
