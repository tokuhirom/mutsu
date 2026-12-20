use Test;

# ADR-22739: a specialized method body reads a class-scoped `my $.x`
# accessor (as ML::TriesWithFrequencies' `self.trieRootLabel` does) and builds
# an object from a single `key => value` named argument. Each call runs in sink
# position, past the tier's settling count.

plan 5;

role Labeled {
    has $.k;
    my Str $.rootLabel = 'ROOT';
}

class Node does Labeled {
    has @.made;
    method mk($x) { my $r = Node.new(k => self.rootLabel); @!made.push: $r.k; $r }
}

class Other does Labeled {
    method rootLabel { 'OTHER' }
    has @.made;
    method mk($x) { my $r = Other.new(k => self.rootLabel); @!made.push: $r.k; $r }
}

my $n = Node.new(k => 1);
for ^300 { $n.mk($_) }
is $n.mk(1).k, 'ROOT', 'the class-scoped accessor is read in the body';
is $n.made.unique.join(','), 'ROOT', 'every call saw the same label';

my $o = Other.new(k => 1);
for ^300 { $o.mk($_) }
is $o.mk(1).k, 'OTHER', 'a user method of the same name wins';

class Plain {
    my $.label = 'P';
    has $.k;
    method mk($x) { Plain.new(k => self.label ~ $x) }
}
my $p = Plain.new(k => 0);
for ^300 { $p.mk($_) }
is $p.mk(9).k, 'P9', 'a class (not role) scoped accessor';
is Node.new(k => 7).k, 7, 'a plain single named argument still builds';
