use Test;

# Subscripts on an instance of a class that `is Array` / `is Hash` address the
# inherited elements (#23244).

class A is Array { }
class H is Hash { }

{
    my $i = A.new(1, 2, 3);
    $i[*-1] = 9;
    is $i.gist, '[1 2 9]', '[*-1] = v';
    $i[0, 1] = 5, 6;
    is $i.gist, '[5 6 9]', 'a slice';
    $i[1..*] = 7, 8;
    is $i.gist, '[5 7 8]', 'an open-ended range';
    $i[*] = 1, 2, 3;
    is $i.gist, '[1 2 3]', 'a Whatever';
    $i[0, 1] = 4;
    is $i.gist, '[4 (Any) 3]', 'a value too few';
    $i[*-1]++;
    $i[*-3] += 10;
    is $i.gist, '[14 (Any) 4]', '++ and += on [*-1]';
    throws-like { $i[*-9] = 1 }, X::OutOfRange, 'an index before the start';
    isa-ok $i, A, 'the object stays what it was';
}

{
    my $i = A.new(1, [2, 3]);
    $i[1][*-1] = 5;
    is $i.gist, '[1 [2 5]]', 'an element below an element';
    $i[2;0] = 9;
    is $i.gist, '[1 [2 5] [9]]', 'two dimensions';
    $i[*-1]:delete;
    is $i.elems, 2, ':delete of the last element shortens the array';
    is ($i[0]:delete), 1, ':delete answers the element';
    is $i.elems, 2, ':delete of another one does not';
}

{
    my @a is A = 1, 2, 3;
    @a[*-1] = 8;
    is @a.gist, '[1 2 8]', 'my @a is A';
    @a[0, 1, 2]:delete;
    is @a.elems, 0, ':delete of a slice';
}

{
    my $i = A.new(1, 2, 3);
    my $r := $i[*-1];
    $r = 7;
    is $i.gist, '[1 2 7]', ':= to an element';
    $_++ for $i[0, 1];
    is $i.gist, '[2 3 7]', 'for over a slice';
    $_++ for @$i;
    is $i.gist, '[3 4 8]', 'for over @$i';
    $_++ for |$i;
    is $i.gist, '[4 5 9]', 'for over |$i';
    my $c = $i.clone;
    $c[0] = 0;
    $c[1]:delete;
    is $i.gist, '[4 5 9]', 'a clone has elements of its own';
}

{
    class Holder { has $.a = A.new(1, 2) }
    my $h = Holder.new;
    $h.a[*-1] = 9;
    is $h.a.gist, '[1 9]', 'through an accessor';
    my %h = a => A.new(1, 2);
    %h<a>[*-1] = 9;
    is %h<a>.gist, '[1 9]', 'in a hash element';
    my $x = [1, 2, 3];
    $_++ for $x[0, 1];
    is $x.gist, '[2 3 3]', 'for over a slice of a plain Array in a scalar';
}

{
    my $h = H.new;
    $h<a b> = 1, 2;
    is $h.sort.gist, '(a => 1 b => 2)', 'a slice of an is Hash instance';
    ok 'a' ~~ $h, 'a key ~~ the hash';
    nok 'c' ~~ $h, 'a missing one does not';
}

{
    my $i = A.new(1, 2);
    ok $i ~~ (1, 2), '~~ a list';
    nok $i ~~ (1, 3), '~~ another list';
    ok (1, 2) ~~ $i, 'a list ~~ the instance';
    ok $i.list === $i, '.list is the instance';
    is $i.eager.^name, 'A', '.eager too';
    is $i.cache.^name, 'A', '.cache too';
}

{
    class Doubling is Array { method ASSIGN-POS($i, $v) { nextwith($i, $v * 2) } }
    my $i = Doubling.new(1, 2);
    $i[*-1] = 3;
    is $i.gist, '[1 6]', 'ASSIGN-POS gets [*-1] as a number';
    $i[0, 1] = 3, 4;
    is $i.gist, '[3 4]', 'a slice does not call ASSIGN-POS';
}

done-testing;
