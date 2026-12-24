use Test;

# The list methods of an Array held in a variable, an element or an attribute
# hand out the element containers, as those of an `@` variable do (#23277).

plan 27;

sub written(&code) { my $x = [1, 2, 3]; code($x); $x.join(',') }

is written({ $_++ for $^x.map({ $_ }) }), '2,3,4', 'for .map';
is written({ $_++ for $^x.list.map({ $_ }) }), '2,3,4', 'for .list.map';
is written({ $_++ for $^x.skip(1) }), '1,3,4', 'for .skip';
is written({ $_++ for $^x.rotate(1) }), '2,3,4', 'for .rotate';
is written({ $_++ for $^x.reverse }), '2,3,4', 'for .reverse';
is written({ $_++ for $^x.sort }), '2,3,4', 'for .sort';
is written({ $_++ for $^x.head(2) }), '2,3,3', 'for .head';
is written({ $_++ for $^x.grep(* > 1) }), '1,3,4', 'for .grep';
is written(-> $x { my $l = $x.map({ $_ }); $l[0] = 9 }), '9,2,3', 'a stored .map';
is written(-> $x { my $l = $x.skip(1); $l[0] = 9 }), '1,9,3', 'a stored .skip';
is written(-> $x { my $l = $x.reverse; $l[0] = 9 }), '1,2,9', 'a stored .reverse';
throws-like { my $x = [1, 2, 3]; my $l = $x.List; $l[0] = 9 }, X::Assignment::RO, 'a stored .List';
is written(-> $x { my $l = $x.Seq; $l[0] = 9 }), '9,2,3', 'a stored .Seq';
is written(-> $x { $x.reverse[0] = 9 }), '1,2,9', 'an element of .reverse';
is written(-> $x { my $l = $x.list; $l.push(4) }), '1,2,3,4', '.list is the Array';

{
    my %h = a => [1, 2, 3];
    $_++ for %h<a>.reverse;
    is %h<a>.join(','), '2,3,4', 'an Array in a Hash';
    my @a = [1, 2], [3, 4];
    $_++ for @a[0].map({ $_ });
    is @a[0].join(','), '2,3', 'an Array in an Array';
}
{
    my class Box { has @.a = 1, 2, 3 }
    my $o = Box.new;
    $_++ for $o.a.reverse;
    is $o.a.join(','), '2,3,4', 'an Array behind an accessor';
}
{
    my %h = a => 1, b => 2;
    my $x = %h;
    my $l = $x.values;
    $l[0] = 9;
    is %h.values.grep(9).elems, 1, 'a stored .values of a held Hash';
}

# A step on an element of a stored Seq.
{
    my @a = 1, 2, 3;
    my $r = @a.list.map({ $_ });
    $r[0]++;
    is @a.join(','), '2,2,3', '.list.map';
    my $s = @a.eager.reverse;
    $s[0]++;
    is @a.join(','), '2,2,4', '.eager.reverse';
    my $t = @a.list.skip(1);
    $t[0]++;
    is @a.join(','), '2,3,4', '.list.skip';
}

# What has no container is still refused, and other receivers are unchanged.
{
    my $x = (3, 1, 2);
    my $l = $x.list;
    throws-like { $l[0] = 9 }, X::Assignment::RO, 'a held List';
    my $s = (3, 1, 2).Seq;
    is $s.skip(1).join(','), '1,2', 'a held Seq';
    is 5.map({ $_ }).join(','), '5', 'an Int';
    my $r = 1 .. 5;
    is $r.skip(2).join(','), '3,4,5', 'a held Range';
    my $i = 1 .. *;
    is $i.map({ $_ })[^3].join(','), '1,2,3', 'an endless Range';
}
