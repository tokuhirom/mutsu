use Test;

# `.item`, `item(...)` and `$(...)` answer the container of a variable or an
# element (#23831).

plan 24;

{
    my $x = 1;
    my $y := $x.item;
    $y = 5;
    is $x, 5, 'my $y := $x.item';
    my $z := item($x);
    $z = 6;
    is $x, 6, 'my $z := item($x)';
    my $w := $($x);
    $w = 7;
    is $x, 7, 'my $w := $($x)';
    my $v := (item $x);
    $v = 8;
    is $x, 8, 'my $v := (item $x)';
    my $u;
    $u := $x.item;
    $u = 9;
    is $x, 9, '$u := $x.item';
    ok ($u := $x.item) =:= $x, 'a bind as an expression';
    ok $y =:= $x, '=:= holds';
}

{
    my @a = 1, 2;
    my $y := @a[0].item;
    $y = 5;
    is-deeply @a, [5, 2], 'an array element';
    my %h = a => 1;
    my $z := item(%h<a>);
    $z = 3;
    is-deeply %h, { a => 3 }, 'a hash element';
    my $s := @a[0, 1].item;
    is-deeply $s, $(5, 2), 'a slice';
    my $l := @a.item;
    $l.push(3);
    is-deeply @a, [5, 2, 3], 'an array';
}

{
    my $x = 1;
    $x.item++;
    is $x, 2, '$x.item++';
    ++$x.item;
    is $x, 3, '++$x.item';
    is item($x)++, 3, 'item($x)++ answers the old value';
    is $x, 4, 'and steps the variable';
    is ++item($x), 5, '++item($x)';
    item($x)--;
    is $x, 4, 'item($x)--';
    my @a = 1, 2;
    .item++ for @a;
    is-deeply @a, [2, 3], '.item++ on the topic';
    @a[1].item++;
    is-deeply @a, [2, 4], '@a[1].item++';
}

{
    my $x = 1;
    item($x) = 3;
    is $x, 3, 'item($x) = ...';
    item($x) += 4;
    is $x, 7, 'item($x) += ...';
    my %h;
    item(%h<a>) = 3;
    is-deeply %h, { a => 3 }, 'item(%h<a>) = ...';
}

{
    my sub item($a) is rw { state $answer = 0; $answer }
    my $x = 1;
    item($x) = 3;
    is-deeply ($x, item(2)), (1, 3), 'a user routine of that name';
}

{
    my sub item($a) is rw { state $answer = 0; $answer }
    my $x = 1;
    item($x)++;
    my $y := item($x);
    is-deeply ($x, $y), (1, 1), 'its result is stepped and bound to';
}
