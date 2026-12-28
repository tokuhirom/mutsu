use Test;
plan 13;

my @a;
my $i = 0;
$_++ for map { @a[$i++] = $_ }, 1, 2;
is-deeply @a, [2, 3], 'map returns the assigned elements (#23890)';
is $i, 2, 'each subscript runs once';

my %h;
$_++ for map { %h{$_} = $_ }, 1, 2;
is %h<1>, 2, 'a hash store returns the element';
is %h<2>, 3, 'the second hash element is writable too';

my @b;
for (1..3).map({ @b[0] = $_ }) {
    $_ += 10;
    last;
}
is-deeply @b, [11], 'last stops before the next store';
my $list = (1..3).map({ @b[0] = $_ }).List;
is $list.join(','), '3,3,3', 'List keeps all references to the same element';
@b[0] = 4;
is $list.join(','), '4,4,4', 'later writes remain visible';
is (1..3).map({ @b[0] = $_ }).join(','), '1,2,3', 'join reads each store immediately';
my @copy = (1..3).map({ @b[0] = $_ });
is-deeply @copy, [1, 2, 3], 'array assignment copies each value as it arrives';

my Int @typed = 1, 2;
$_++ for (^2).map({ @typed[$_] += 3 });
is-deeply @typed.List, (5, 6), 'compound assignment preserves typed elements';
dies-ok { for (^2).map({ @typed[$_] = 1 }) { $_ = "bad" } }, 'the type check survives';
my @fixed[1];
dies-ok { $_++ for (5,).map({ @fixed[0] = $_ }) }, 'a shaped store returns an immutable value';
is @fixed[0], 5, 'the shaped store completed';
