use Test;

# #19998: `IterationBuffer.AT-POS` is `is raw`, so assigning to its result
# writes through the stored container and refuses a stored value, as in rakudo.
plan 5;

my $g := IterationBuffer.new;
my $w = 1;
$g.push($w);
$g.AT-POS(0) = 9;
is $g.AT-POS(0), 9, 'the assignment reaches the element';
is $w, 9, 'and the container the buffer stores';

throws-like { $g.AT-POS(3) = 5 }, X::Assignment::RO,
    message => "Cannot modify an immutable 'Mu' type object",
    'past the end there is no container';
is $g.elems, 1, 'and the buffer does not grow';

my $b := IterationBuffer.new;
$b.push(1);
throws-like { $b.AT-POS(0) = 2 }, X::Assignment::RO,
    message => 'Cannot modify an immutable Int (1)',
    'a stored value is immutable';
