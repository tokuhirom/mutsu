use Test;

plan 8;

class Parent {
    has @.members is Set;
    method replace-members($members) { @!members := $members }
    method replacer() { -> $members { @!members := $members } }
}

class Child is Parent { }

my $child = Child.new;
$child.replace-members(set <a b>);
is $child.members.^name, 'Set', 'an inherited attribute binds its declared container type';
ok 'a' (elem) $child.members, 'the bound container keeps its contents';
throws-like { $child.replace-members(<c d>) }, X::TypeCheck::Binding,
    expected => Set, 'reject a Positional when the attribute declares Set';
ok 'a' (elem) $child.members, 'a rejected bind preserves the current container';

my &replace = $child.replacer;
replace(set <c d>);
ok 'd' (elem) $child.members, 'a closure uses the type from its declaring method';

class Mutable {
    has @.members is SetHash;
    method replace-members($members) { @!members := $members }
}
my $set = SetHash.new('x');
my $mutable = Mutable.new;
$mutable.replace-members($set);
$set<y> = True;
ok 'y' (elem) $mutable.members, 'binding preserves the supplied mutable container';

role Counted {
    has %.counts is Bag;
    method replace-counts($counts) { %!counts := $counts }
}
class Counter does Counted { }
my $counter = Counter.new;
$counter.replace-counts(bag <a a b>);
is $counter.counts<a>, 2, 'a role attribute binds the declared Bag';
throws-like { $counter.replace-counts(%(a => 1)) }, X::TypeCheck::Binding,
    expected => Bag, 'reject a Hash when the attribute declares Bag';
