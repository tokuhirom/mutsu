use Test;

plan 25;

# A lazy subscript of an array whose own elements are not read yet.
{
    my @a = lazy 1..6;
    is-deeply (@a[lazy 0..1]:delete), (1, 2), ':delete answers the elements';
    is-deeply @a[^5], (Any, Any, 3, 4, 5), 'and the ones behind keep their places';
    my @e = 1..*;
    @e[lazy 0..1]:delete;
    is-deeply @e[^5], (Any, Any, 3, 4, 5), 'in an endless array';
    my @g = lazy gather { take $_ for 1..6 };
    @g[lazy (2, 4)]:delete;
    is-deeply @g[^6], (1, 2, Any, 4, Any, 6), 'in one a gather fills';
    my %h = a => [lazy 1..6];
    %h<a>[lazy 0..1]:delete;
    is-deeply %h<a>[^5], (Any, Any, 3, 4, 5), 'in an element of a hash';
    my class C {
        has @.a = lazy 1..6;
        method d { @!a[lazy 0..1]:delete; @!a[^5] }
        method b { @!a[lazy 0..1] := 7, 8; @!a[^5] }
    }
    is-deeply C.new.d, (Any, Any, 3, 4, 5), 'in an attribute';
    is-deeply C.new.b, (7, 8, 3, 4, 5), 'a bind in an attribute';
}
{
    my @a = lazy 1..6;
    @a[lazy 0..1] := 7, 8;
    is-deeply @a[^5], (7, 8, 3, 4, 5), 'a bind keeps the elements behind it';
    @a = lazy 1..6;
    @a[lazy (2, 4)] := 7, 8;
    is-deeply @a[^6], (1, 2, 7, 4, 8, 6), 'and the ones between';
    @a = lazy 1..6;
    my @i = lazy 0..1;
    @a[@i] := 7, 8;
    is-deeply @a[^5], (7, 8, 3, 4, 5), 'through an array with lazy elements';
    my $r = [lazy 1..6];
    $r[lazy 0..1] := 7, 8;
    is-deeply $r[^5], (7, 8, 3, 4, 5), 'of an array in a scalar';
    my @e = 1..*;
    @e[lazy 1, 3] := 7, 8;
    is-deeply @e[^5], (1, 7, 3, 8, 5), 'of an endless array';
}

# `*-1` counts the elements of whatever is indexed.
{
    my class P {
        method AT-POS($i) { $i * 10 }
        method EXISTS-POS($i) { $i < 3 }
        method elems { 3 }
    }
    my $s = (1, 2, 3).Seq;
    is-deeply $s[lazy (*-1, 0)], (3, 1), 'a Seq';
    is-deeply $s[1], 2, 'which can still be read';
    is-deeply (1, 2, 3).map(* + 1)[lazy (*-1, 0)], (4, 2), 'a map';
    is-deeply Buf.new(1, 2, 3)[lazy (*-1, 0)], (3, 1), 'a Buf';
    is-deeply (1..5)[lazy (*-1, *-2, 7, 0)], (5, 4), 'a Range, up to the first that is not there';
    is-deeply P.new[lazy (*-1, 0, 5)], (20, 0), 'an object with the methods for it';
    is-deeply 5[lazy (*-1, 0)], (5, 5), 'a lone value';
    throws-like { (1..*)[lazy (*-1, 0)].elems }, X::Cannot::Lazy, 'an endless Range refuses';
}

# A dimension refuses an index behind its end.
{
    my @s[3] = 1, 2, 3;
    throws-like { @s[lazy 0..8].elems }, Exception, message => /"out of range"/, 'a read behind a dimension';
    is-deeply @s[lazy 0..8]:exists, (True, True, True), 'but not :exists';
    is-deeply @s[lazy 0..1], (1, 2), 'nor one within it';
    @s[lazy 0..8] = 4, 5, 6, 7;
    is-deeply @s[0, 1, 2], (4, 5, 6), 'nor a store';
    my @u[3];
    is-deeply @u[lazy 0..2], (), 'an element without a value is not there';
}
