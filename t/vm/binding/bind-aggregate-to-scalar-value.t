use Test;

# `%g := $h` binds the hash `$h` holds, not the variable `$h`.

plan 14;

{
    my $h = { a => 1 };
    my %g := $h;
    %g<b> = 2;
    is $h<b>, 2, 'the bound name and the scalar share the hash';
    $h = { x => 1 };
    is-deeply %g, { a => 1, b => 2 }, 'an assignment to the scalar leaves the bound hash';
}
{
    my $h = { a => 1 };
    my %g;
    %g := $h;
    %g = q => 4;
    is-deeply $h, { q => 4 }, 'an assignment to the bound name stores into the shared hash';
    $h = 5;
    is-deeply %g, { q => 4 }, 'a rebound hash does not follow the scalar';
}
{
    my $a = [1];
    my @g;
    @g := $a;
    @g.push: 2;
    is-deeply $a, [1, 2], 'a rebound array shares the array';
    $a = [5];
    is-deeply @g, [1, 2], 'a rebound array does not follow the scalar';
}
{
    my @rows = { a => 1 }, [1];
    my %g;
    %g := @rows[0];
    my @g;
    @g := @rows[1];
    @rows = 7, 8;
    is-deeply %g, { a => 1 }, 'a hash bound to an element keeps its hash';
    is-deeply @g, [1], 'an array bound to an element keeps its array';
}
{
    my $h = { a => 1 };
    my &set = { $h = { x => 1 } };
    my %g := $h;
    set();
    is-deeply %g, { a => 1 }, 'a write from a closure does not reach the bound hash';
}
{
    our $h = { a => 1 };
    our %g := $h;
    $h = { x => 1 };
    is-deeply %g, { a => 1 }, '`our` variables';
}
{
    my %tree;
    my %cur := %tree;
    for <a b> { %cur{$_} = {}; %cur := %cur{$_} }
    is-deeply %tree, { a => { b => {} } }, 'a rebind walks down a tree';
}
{
    my $s = set(1);
    my %g := $s;
    $s = 3;
    is-deeply %g, set(1), 'a Set';
}
sub fill($h) { my %g := $h; %g<z> = 1 }
my %q = a => 1;
fill(%q);
is-deeply %q, { a => 1, z => 1 }, 'a bound parameter writes the caller\'s hash';
{
    my $h = { a => 1 };
    my %g := $h;
    my %k := %g;
    $h = Nil;
    %k<l> = 2;
    is-deeply %g, { a => 1, l => 2 }, 'a second bound name';
}
