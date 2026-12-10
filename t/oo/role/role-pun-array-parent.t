use Test;

role ArrayRole is Array {
    method label { 'role method' }
}

my $value = ArrayRole.new;
is-deeply $value.^mro.map(*.^name).List, <ArrayRole Array List Cool Any Mu>,
    'the builtin parent is visible after construction';
is $value.label, 'role method', 'the pun keeps its own methods';
$value.push(1);
is $value[0], 1, 'the pun has mutable Array backing storage';
is-deeply $value.List, (1,), 'the inherited List method sees the same storage';
is-deeply ArrayRole.new(2, 3).List, (2, 3), 'the inherited constructor takes positionals';

done-testing;
