use Test;

# A chained subscript store whose inner entry is a QuantHash is that
# QuantHash's own element store, as the direct one is (#21240).

plan 9;

my $set = SetHash.new;
my %holder = s => $set;
%holder<s><e> = True;
ok $set<e>, 'the store reaches the SetHash every holder shares';

my %h = s => SetHash.new;
%h<s><x> = True;
is-deeply %h<s>.keys, ('x',).Seq, 'a SetHash entry takes the key';
%h<s><x> = False;
is %h<s>.elems, 0, 'a False weight removes it';

my %b = s => BagHash.new;
%b<s><e> = 3;
is %b<s><e>, 3, 'a BagHash entry takes an Int weight';
%b<s><e> = 0;
is %b<s>.elems, 0, 'a zero weight removes the key';

my %m = s => MixHash.new;
%m<s><e> = 0.5;
is %m<s><e>, 0.5, 'a MixHash entry takes a Real weight';

my %k = s => SetHash.new;
%k<s>{42} = True;
isa-ok %k<s>.keys[0], Int, 'an object key keeps its type';

my %i = s => Set.new;
throws-like { %i<s><e> = True }, X::Assignment::RO,
    message => 'Cannot modify an immutable Set (Set())',
    'an immutable Set entry refuses the store';
my %ib = s => Bag.new;
throws-like { %ib<s><e> = 1 }, X::Assignment::RO, 'so does an immutable Bag';
