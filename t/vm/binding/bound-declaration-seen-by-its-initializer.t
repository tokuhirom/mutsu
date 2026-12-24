use Test;

# In `my @a := INIT` a closure of INIT sees the list `@a` is bound to, not the
# array the declaration made (#23615). Checked against rakudo 2026.11.

plan 20;

{
    my @a := (1, 2).map({ @a.^name }).list;
    is @a.join(' '), 'List List', 'a .map block';
}
{
    my @a := gather { take 1; take @a.^name; take @a[0] + 1 }.list;
    is @a[1], 'List', 'a gather block: the bound list';
    is @a[2], 2, '... and its earlier elements';
}
{
    my @a := (3, { @a.elems });
    is @a[1](), 2, 'a block that runs later';
    my @b := [ { @b.elems } ];
    is @b[0](), 1, 'a block in an array';
    my @c := [1, { @c.push(3); @c.elems }];
    is @c[1](), 3, '... that writes to it';
}
{
    my %h := Map.new((a => { %h.^name }));
    is %h<a>(), 'Map', 'a hash';
    my %g := %( a => { %g.elems } );
    is %g<a>(), 1, '... and a Hash';
}
{
    my @a = 1, 2;
    { my @a := (3, { @a.elems, @a.^name }); is-deeply @a[1](), (2, 'List'), 'an inner declaration' }
    is-deeply @a, [1, 2], '... leaves the outer variable alone';
}
{
    sub counter { my @a := (1, { @a.elems }) }
    is counter()[1](), 2, 'the value of a routine';
    my @seen;
    for 1..2 { my @a := ($_, { @a[0] }); @seen.push(@a[1]) }
    is @seen.map({ $_() }).join(' '), '1 2', 'one list per turn of a loop';
}
{
    my @a := (1, 2).map({ @a.^name }).list;
    throws-like { @a[0] = 3 }, X::Assignment::RO, 'the bound list stays immutable';
    my @b := (1, 1, { @b[0] + $^a } ... *).cache;
    is @b[^4].join(' '), '1 1 2 3', 'a lazy list';
}

# The same for a variable declared before.
{
    my %h;
    my $g = Map.new((a => { %h.^name }));
    %h := Map.new((b => 1));
    is $g<a>(), 'Map', 'a block in a pair handed to a method';
    sub pass($p) { $p }
    my @b;
    my $p = pass((a => { @b.^name }));
    @b := (1, 2);
    is $p.value.(), 'List', '... and to a sub';
}
{
    my @a;
    my $size = { @a.elems };
    @a := (1, 2).map({ $_ }).list;
    throws-like { @a[0] = 3 }, X::Assignment::RO, 'an element of a bound list a block captured';
    is-deeply @a.List, (1, 2), '... is not written';
    is $size(), 2, '... and the block sees the list';
    my $s = gather { take 1; take 2 };
    my $count = { $s.elems };
    try $s[0] = 5;
    is $s.join(' '), '1 2', 'the same for a gathered sequence';
}
