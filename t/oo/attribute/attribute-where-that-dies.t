use Test;

# An exception in an attribute's `where` reaches the caller, and the block sees
# the value without a container (#23636).

plan 9;

class Dies { has $.v is rw where { die 'no' } }
throws-like { Dies.new(v => 5) }, X::AdHoc, message => 'no', 'in `new`';
my $dies = Dies.new;
throws-like { $dies.v = 3 }, X::AdHoc, message => 'no', 'in an accessor store';

class Fails { has $.v where { fail 'no' } }
throws-like { Fails.new(v => 5) }, X::AdHoc, message => 'no', '`fail` too';

class Inside { has $!v where { die 'no' }; method set { $!v = 5 } }
throws-like { Inside.new.set }, X::AdHoc, message => 'no', 'in an assignment inside the class';

class Elements { has @.v where { die 'no' } }
throws-like { Elements.new(v => [5]) }, X::AdHoc, message => 'no', 'for an element';

class Default { has $.v where { die 'no' } = 5 }
throws-like { Default.new }, X::AdHoc, message => 'no', 'for a default';

class Writes { has $.v where { $_ = 5 } }
throws-like { Writes.new(v => 5) }, X::AdHoc, message => /immutable/, 'the topic cannot be assigned';

class Range { has $.v where * > 3 }
throws-like { Range.new(v => 1) }, X::TypeCheck::Assignment, 'a refused value is a type error';
is Range.new(v => 4).v, 4, 'an accepted one is stored';
