use Test;

# A whole-hash assignment moves the entries of a hash that nothing else holds
# into the variable's container instead of copying them (#23857). What the
# program sees of the containers must be what a copy gives.

plan 20;

{
    my %h = a => 1;
    my %alias := %h;
    my $id = %h.WHICH;
    %h = (b => 2, c => 3).map({ .key => .value });
    is-deeply %alias, %(b => 2, c => 3), 'an alias sees the new entries';
    is %h.WHICH, $id, 'the variable is the same container';
}

{
    my %h = a => 1;
    my &set = { %h = [1, 2].map({ $_ => $_ }) };
    my %alias := %h;
    my $id = %h.WHICH;
    set();
    is-deeply %alias, %(1 => 1, 2 => 2), 'the same from a closure';
    is %h.WHICH, $id, 'and the same container';
}

{
    my %g = a => [1, 2];
    my %h = %g;
    %h<b> = 1;
    %h<a> = 5;
    is-deeply %g, %(a => [1, 2],), 'a copied variable is left alone';
    %h = %g;
    %h<a>.push(3);
    is-deeply %g<a>.List, (1, 2, 3), 'the Array in it is shared';
    isnt %h.WHICH, %g.WHICH, 'two containers';
}

{
    my $kept;
    sub fresh() { my %x = a => 1; $kept = %x.WHICH; %x }
    my %h = fresh();
    isnt %h.WHICH, $kept, 'a returned hash is copied into a container of its own';
    my @seen;
    sub leaky() { my %x = a => 1; @seen.push(%x); %x }
    my %k = leaky();
    %k<a> = 9;
    is @seen[0]<a>, 1, 'and one that is still held is not changed through it';
}

{
    my %h = a => 1;
    %h = %h.map({ .key ~ 'x' => .value + 1 });
    is-deeply %h, %(ax => 2), 'filled from itself';
    %h = %h;
    is-deeply %h, %(ax => 2), 'assigned to itself';
    %h = b => 3, %h;
    is-deeply %h, %(b => 3, ax => 2), 'with itself among the items';
}

{
    my %h = a => 1;
    %h = :b(%h);
    ok %h<b> === %h, 'a hash that holds itself';
}

{
    my %h is default(42) = a => 1;
    %h = [1, 2].map({ $_ => $_ });
    is %h<zz>, 42, 'the default stays';
    my Int %t = a => 1;
    %t = [1, 2].map({ $_ => $_ });
    is %t.of.^name, 'Int', 'and so does the element type';
    throws-like { %t = [1, 2].map({ $_ => "s$_" }) }, X::TypeCheck::Assignment,
        'which is checked';
    my %o{Int};
    %o = [1, 2].map({ $_ => $_ });
    is-deeply %o.keys.sort.List, (1, 2), 'an object hash keeps its keys';
}

{
    my %h;
    for ^3 -> $i { %h = [1, 2].map({ $_ + $i => $_ }) }
    is-deeply %h.keys.sort.List, ('3', '4'), 'filled again and again';
    my %m := Map.new((a => 1));
    my %c = %m;
    %c<a> = 2;
    is %m<a>, 1, 'a Map gives its entries';
    is %c.^name, 'Hash', 'to a Hash';
}
