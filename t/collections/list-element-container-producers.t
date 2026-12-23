use Test;

# Containers of a list literal's elements through accessors and list methods
# (#23146).

plan 26;

class C { has $.x is rw = 1; has $.ro = 5; has @.a = 1, 2 }

{
    my $o = C.new;
    for $o.x, 3 { $_ = 9; last }
    is $o.x, 9, 'the topic of a list aliases an `is rw` accessor';
    for $o.x, 3 -> $a is rw { $a = 8; last }
    is $o.x, 8, 'so does an `is rw` parameter';
    ($o.x, 3)[0] = 7;
    is $o.x, 7, 'and an element of the list';
    my @l := ($o.x, 3);
    @l[0] = 6;
    is $o.x, 6, 'and of a bound list';
    ($o.x, 3).map({ $_ = 4 if $_ == 6 }).sink;
    is $o.x, 4, 'and the topic of .map';
    my $l = ($o.x, 3);
    $o.x = 2;
    is $l, (2, 3), 'the list sees a later write';
    my @copy = $o.x, 3;
    $o.x = 1;
    is @copy, [2, 3], 'an Array holds a copy';
    throws-like { for $o.ro, 3 { $_ = 9 } }, Exception, 'a read-only accessor hands over a value';
    is $o.ro, 5, 'which stays';
    is ($o.a, 3).elems, 2, 'an array attribute is one item';
    is ($o.a, 3)[0], [1, 2], 'with its elements';
    my ($p, $q) = $o.x, $o.ro;
    $p = 3;
    is $o.x, 1, 'a list assignment copies';
}

{
    my $u = 1;
    ($u, 2).sort.map({ $_ = 9 if $_ == 1 }).sink;
    is $u, 9, '.sort hands out the variable';
    is ($u, 2).sort, (2, 9), 'in the order of the values';
    is ($u, 2).sort(-*), (9, 2), 'also with a key';
    is ($u, 2).sort[1].VAR.^name, 'Scalar', 'its element is a container';
}

{
    my $u = 1;
    is ($u, 2).deepmap({ $_ = 9 if $_ == 1; 3 }), (3, 3), '.deepmap maps';
    is $u, 9, 'and writes the variable';
}

{
    my $u = 1;
    throws-like { ($u, 2).map(-> $a is rw { $a = 9 }).sink }, X::Parameter::RW,
        'an `is rw` parameter of .map refuses the bare item';
    is $u, 9, 'after the variable was written';
    throws-like { ($u, 2, 3, 4).map(-> $a is rw, $b { $a = 8 }).sink }, X::Parameter::RW,
        'also one of two parameters';
}

{
    my $u = 1;
    throws-like { ($u, 2).reverse.map({ $_ = 9 }).sink }, Exception, '.reverse keeps the bare item bare';
    throws-like { ($u, 2).kv.map({ $_ = 9 }).sink }, Exception, 'and .kv its keys';
    is ($u, 1)[0].VAR.dynamic, False, '.VAR.dynamic of an element';
    is ($u, 2)[*-2].VAR.name, '$u', '.VAR.name through a `*-N` subscript';
    is ($u, 2)[*-1].VAR.^name, 'Int', 'which leaves the bare item bare';
}
