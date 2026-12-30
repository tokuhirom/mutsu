use Test;

# A closure whose value is a captured variable hands out the container the
# variable is bound to, not the cell that holds the binding.

plan 11;

{
    my @a = 1, 2; my $q = 0; $q := @a[0];
    my $s = sub () is rw { $q };
    $s() = 3;
    is-deeply @a, [3, 2], 'a sub that is rw';
    is $q, 3, '... and the variable';
    $q := @a[1];
    $s() = 4;
    is-deeply @a, [3, 4], '... after another bind';
    $s()++;
    is-deeply @a, [3, 5], '++';
    my $r := $s(); $r = 7;
    is-deeply @a, [3, 7], 'a bind to what it answers';
}
{
    my %h = a => 1; my $q = 0; $q := %h<a>;
    my $s = { $q };
    $s() = 3;
    is-deeply %h, {a => 3}, 'a block over an element of a hash';
}
{
    my @a = 1, 2; my $q = 0;
    my $s = sub () is raw { if 1 { $q } else { 2 } };
    $q := @a[0];
    $s() = 3;
    is-deeply @a, [3, 2], 'a bind after the closure, and a conditional';
}
{
    my $x = 1; my $q = 0; $q := $x;
    my $s = sub () is rw { $q };
    $s() = 3;
    is $x, 3, 'a variable';
    $q := 7;
    throws-like { $s() = 4 }, Exception, 'a value is refused';
    is $q, 7, '... and kept';
    is $x, 3, '... with the variable bound before';
}
