use Test;

# What the parameter of a `for` binds, by the source the loop reads.

# A loop that only reads leaves its source alone.
{
    my @a = 1, 2, 3;
    for @a.kv -> \v { }
    is-deeply @a, [1, 2, 3], '.kv with one parameter changes nothing';
    for @a.kv -> \v { try v = 9 }
    is-deeply @a, [9, 9, 9], '... and its elements are containers';
    my %h = a => 1;
    for %h -> \p { p.value = 5 }
    is-deeply %h, {a => 5}, 'a Pair of a hash is not written back as the value';
}

# The elements of an array, through a slip, a slice, a choice.
{
    my @a = 1, 2;
    my $x = 3;
    try { for |@a { $_ = 9 } }
    is-deeply @a, [9, 9], '|@a in a try';
    try { for |@a, $x { $_ = 8 } }
    is-deeply [@a, $x], [[8, 8], 8], '|@a, $x in a try';
    for (@a[0] // 1) { $_ = 7 }
    is-deeply @a, [7, 8], '(@a[0] // 1)';
    for @a[1] || 1 { $_ = 6 }
    is-deeply @a, [7, 6], '@a[1] || 1';
    given @a[0] // 1 { $_ = 5 }
    is-deeply @a, [5, 6], 'given @a[0] // 1';
    for @a.pick(*).sort { $_ = 4 }
    is-deeply @a, [4, 4], '@a.pick(*).sort';
    my $i = 0;
    for (@a[$i++] // 1) { $_ = 3 }
    is-deeply [@a, $i], [[3, 4], 1], 'the subscript of a choice runs once';
}
{
    my @a = 1, 2;
    for (@a) <-> $p, $q { $p = 8 }
    is-deeply @a, [8, 2], '(@a) <-> $p, $q';
    for do { @a } -> \p, $q { p = 7 }
    is-deeply @a, [7, 2], 'do { @a } -> \p, $q';
    my $r = @a;
    for @$r <-> $p, $q { $q = 6 }
    is-deeply @a, [7, 6], '@$r <-> $p, $q';
}
{
    my %h = a => 1, b => 2;
    for %h{*} { $_ = 9 }
    is-deeply %h, {a => 9, b => 9}, '%h{*}';
    for %h{*} <-> $v { $v = 8 }
    is-deeply %h, {a => 8, b => 8}, '%h{*} <-> $v';
    for |%h { .value = 7 }
    is-deeply %h, {a => 7, b => 7}, '|%h';
}
{
    my class A { has $.a is rw = 1 }
    my @o = A.new, A.new;
    for @o.map(*.a) { $_ = 2 }
    is-deeply @o.map(*.a).List, (2, 2), '.map(*.a) of an rw accessor';
    for @o.map({ .a }) <-> $v { $v = 3 }
    is-deeply @o.map(*.a).List, (3, 3), '.map({ .a })';
}

# A missing element is created by the first store.
{
    my %h = a => 'x';
    for %h<a b> { $_ ~= 'z' }
    is-deeply %h, {a => 'xz', b => 'z'}, '~= over %h<a b>';
    my @a = 1;
    for @a[1, 2] { $_ += 2 }
    is-deeply @a, [1, 2, 2], '+= over @a[1, 2]';
    given %h<c> { $_ ~= 'q' }
    is %h<c>, 'q', '~= in a given';
}

# An item without a container is refused.
{
    my @a = 1, 2;
    my %h = a => 1;
    my $m = Map.new((a => 1));
    throws-like { for @a.rotor(1) { $_ = 9 } }, X::AdHoc, 'the List of a .rotor';
    throws-like { for %h.sort { $_ = 9 } }, X::AdHoc, 'the Pair of a .sort';
    throws-like { for @a.rotor(1) <-> $v { } }, X::Parameter::RW, '.rotor <-> $v';
    throws-like { for %h.sort <-> $v { } }, X::Parameter::RW, '%h.sort <-> $v';
    throws-like { for @a.max <-> $v { } }, X::Parameter::RW, '@a.max <-> $v';
    throws-like { for (gather take 5) <-> $v { } }, X::Parameter::RW, 'gather <-> $v';
    throws-like { for @a Z @a <-> $p, $q { } }, X::Parameter::RW, 'Z <-> $p, $q';
    throws-like { for (1, 2) -> $v is raw { $v = 9 } }, X::AdHoc, '-> $v is raw';
    dies-ok { for $m.values -> \v { v = 9 } }, 'the values of a Map';
    is-deeply $m, Map.new((a => 1)), '... stay as they are';
}
{
    my ($x, $y) = 1, 2;
    for gather { take-rw $x; take-rw $y } <-> $v { $v = 5 }
    is-deeply ($x, $y), (5, 5), 'what take-rw took is a container';
}

done-testing;
