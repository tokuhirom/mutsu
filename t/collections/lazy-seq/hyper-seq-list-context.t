use v6;
use Test;

# `@$s` and `@(...)` cache a hyper or race sequence; `.list` takes its one
# iterator (#24310).
plan 16;

sub fresh { (1..3).hyper.map(* + 1) }
sub refused(&read) {
    my $died = False;
    { my $ = read(); CATCH { when X::Seq::Consumed { $died = True } } }
    $died
}

{
    my $s = fresh;
    is-deeply (@$s).List, (2, 3, 4), '@$s';
    is-deeply (@$s).List, (2, 3, 4), 'and again';
    is $s.elems, 3, 'and a method after it';
}
{
    my $s = fresh;
    is-deeply @($s).List, (2, 3, 4), '@($s)';
    is $s.elems, 3, 'and a method after it';
}
{
    my $s = (1, 2).race;
    my $n = 0;
    $n += $_ for @$s;
    $n += $_ for @$s;
    is $n, 6, 'two loops over a RaceSeq';
    is @$s[0], 1, 'a subscript of it';
    my @a = @$s;
    is-deeply @a, [1, 2], 'a store';
}
{
    my $s = fresh;
    sub same { $s }
    is-deeply @(same()).List, (2, 3, 4), '@(...) of a call';
    nok refused({ $s.elems }), 'caches too';
}
{
    my $s = fresh;
    $s.elems;
    ok refused({ @$s }), '@$s of a consumed sequence';
}
{
    my $s = fresh;
    is-deeply $s.list.List, (2, 3, 4), '.list';
    ok refused({ $s.elems }), '.list takes the iterator';
    $s = fresh;
    $s."list"();
    ok refused({ $s.elems }), 'also by a quoted name';
    $s = fresh;
    my $t = $s.list;
    ok refused({ $s.list }), 'a second .list';
    $s = fresh;
    $s.cache;
    $s.list;
    nok refused({ $s.list }), '.list of a cached one';
}
