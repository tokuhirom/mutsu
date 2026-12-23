use Test;

# An `is copy` parameter owns its container, also when the item is a
# caller's variable (#23107).

plan 15;

{
    my $u = 1;
    my $v = 2;
    for $u, 2 -> $a is copy { $a = 9 }
    is $u, 1, 'for over a mixed list';
    for $u, $v -> $a is copy { $a = 9 }
    is ($u, $v), (1, 2), 'for over variables';
    for ($u) -> $a is copy { $a = 9 }
    is $u, 1, 'for over one parenthesized variable';
    for $u, $v -> $a is copy, $b is rw { $a = 9; $b = 8 }
    is ($u, $v), (1, 8), 'only the `is rw` one of two parameters writes';
}

{
    my $u = 1;
    ($u, 2).map(-> $a is copy { $a = 9 }).sink;
    is $u, 1, '.map';
    ($u, 2).map(sub ($a is copy) { $a = 9 }).sink;
    is $u, 1, '.map with a sub';
    ($u, 2, 3, 4).map(-> $a is copy, $b is copy { $a = 9 }).sink;
    is $u, 1, '.map with two parameters';
    ($u, 2).grep(-> $a is copy { $a = 9; True }).sink;
    is $u, 1, '.grep';
    ($u, 2, 3, 4).grep(-> $a is copy, $b is copy { $a = 9; True }).sink;
    is $u, 1, '.grep with two parameters';
    ($u, 2).first(-> $a is copy { $a = 9; True });
    is $u, 1, '.first';
    ($u, 2).sort(-> $a is copy { $a = 9; 1 }).sink;
    is $u, 1, '.sort';
}

{
    my @a = 1, 2;
    is @a.first(-> $a is copy { $a = 9; True }), 1, '.first answers the element';
    is @a, [1, 2], 'and leaves the array';
    my %h = a => 1;
    %h.values.map(-> $a is copy { $a = 9 }).sink;
    is %h<a>, 1, '.values.map leaves the hash';
    %h.values.first(-> $a is copy { $a = 9; True });
    is %h<a>, 1, '.values.first too';
}
