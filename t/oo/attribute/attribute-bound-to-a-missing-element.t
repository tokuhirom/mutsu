use Test;

# `$!x := %h<new>`: the first store through the attribute makes the element,
# in whatever way the method stores.

plan 17;

class O {
    has $.x is rw = 1;
    method bind(\v)          { $!x := v }
    method inc($p is rw)     { $p++; $!x++ }
    method set($v is rw)     { $!x = $v }
    method nested($v)        { my $c = { $!x = $v }; $c() }
    method add($v is rw)     { for ^3 { $!x += $v } }
}

{
    my %h; my $n = 4;
    my $o = O.new; $o.bind(%h<a>);
    $o.inc($n);
    is-deeply %h, { a => 1 }, '++ makes the element';
    $o.add($n);
    is-deeply %h, { a => 16 }, '+= in a loop goes on in it';
    %h<a> = 3;
    is $o.x, 3, 'the attribute reads the element';
}
{
    my %h; my $o = O.new; $o.bind(%h<a><b>);
    $o.nested(5);
    is-deeply %h, { a => { b => 5 } }, 'a store in a closure makes both levels';
}
{
    my @a; my $o = O.new; $o.bind(@a[2]);
    $o.nested(2);
    is @a.elems, 3, 'an element of an array';
    is @a[2], 2, 'and its value';
    @a[2] = 5;
    is $o.x, 5, 'which the attribute reads';
}

# An Array or a Hash as the value
{
    my %h; my $o = O.new; $o.bind(%h<a>);
    my $q = [1, 2];
    $o.set($q);
    is-deeply %h<a>, [1, 2], 'an array makes the element';
    $q.push(3);
    is-deeply %h<a>, [1, 2, 3], 'and is shared with its variable';
    $o.x = 4;
    is-deeply $q, [1, 2, 3], 'a later store leaves the variable alone';
    is %h<a>, 4, 'and goes to the element';
}
{
    my $s = 3; my $o = O.new; $o.bind($s);
    $o.nested([1, 2]);
    is-deeply $s, [1, 2], 'an array stored into an attribute bound to a variable';
    my %q = a => 1;
    $o.set(my $r = %q);
    is-deeply $s, { a => 1 }, 'and a hash';
}

# The type of the container
{
    my Int $s = 3; my $o = O.new; $o.bind($s);
    my $q = [1, 2];
    throws-like { $o.set($q) }, X::TypeCheck::Assignment, 'an array into an Int variable';
    is $s, 3, 'leaves it';
}
{
    my Int %h; my $o = O.new; $o.bind(%h<a>);
    my $q = { a => 2 };
    throws-like { $o.set($q) }, X::TypeCheck::Assignment, 'a hash into an element of an Int hash';
    is %h.elems, 0, 'makes no element';
}
