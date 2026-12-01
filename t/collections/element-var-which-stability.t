use Test;

plan 7;

my @array = 1, 2;
my $first = @array[0].VAR.WHICH;
is @array[0].VAR.WHICH, $first, 'an array element keeps its Scalar identity';
ok !(@array[0].VAR =:= @array[0].VAR), 'separate element VAR descriptors remain distinct';

my $alias := @array[0];
is $alias.VAR.WHICH, $first, 'a scalar alias shares the element identity';

@array[0] = 3;
is @array[0].VAR.WHICH, $first, 'assignment preserves the element identity';
isnt @array[1].VAR.WHICH, $first, 'different array elements have different identities';

my %hash = key => 4;
my $hash-identity = %hash<key>.VAR.WHICH;
is %hash<key>.VAR.WHICH, $hash-identity, 'a hash element keeps its Scalar identity';

my $hash-alias := %hash<key>;
is $hash-alias.VAR.WHICH, $hash-identity, 'a hash alias shares the element identity';
