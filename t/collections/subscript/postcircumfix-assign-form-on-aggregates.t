use Test;

plan 26;

# A `postcircumfix:<[ ]>` / `postcircumfix:<{ }>` candidate that takes the
# assigned value answers `@a[$i] = $v` and `%h{$k} = $v` of a plain array or
# hash too (#23903).

{
    my $asked = 0;
    my multi sub postcircumfix:<[ ]>(@t, Int:D $i, $v) { $asked++; @t.ASSIGN-POS($i, $v + 100) }

    my @a;
    @a[$_] = $_ for ^3;
    is-deeply @a, [100, 101, 102], 'a store into an array';
    is $asked, 3, 'the candidate ran once per store';
    is (@a[0] = 1), 101, 'the store answers what the candidate answers';

    my $s = [1, 2];
    $s[1] = 5;
    is-deeply $s, [1, 105], 'an array held in a scalar';

    my @n = [1, 2], [3];
    @n[0][1] = 4;
    is-deeply @n[0], [1, 104], 'an element of an element';
    my @d = [[1, 2],],;
    @d[0][0][0] = 4;
    is-deeply @d[0][0], [104, 2], 'three levels deep';

    sub made { $s }
    made()[0] = 7;
    is $s.AT-POS(0), 107, 'a computed target';

    $asked = 0;
    @a[0] += 1;
    @a[0]++;
    @a[0] ~= 'x';
    @n[1][0] += 1;
    (@a[1], @a[2]) = 8, 9;
    is-deeply @a, ['103x', 8, 9], 'a read-modify-write and a list assignment store into the container';
    is $asked, 0, 'the candidate is not asked for them';

    my $x = 3;
    @a[1] := $x;
    is $asked, 0, 'nor for a bind';
    @a[1] = 4;
    is $x, 104, 'a store into a bound element reaches the variable';

    my int @i = 1, 2;
    @i[0] = 4;
    is @i[0], 4, 'a native array has narrower candidates of its own';
}

{
    my class A {
        has @!a = 1, 2;
        method store { @!a[0] = 4; @!a }
    }
    is-deeply A.new.store, [4, 2], 'outside the scope of the candidate CORE stores';
}

class B {
    my multi sub postcircumfix:<[ ]>(@t, Int:D $i, $v) { @t.ASSIGN-POS($i, $v * 2) }
    has @!a = 1, 2;
    method store { @!a[0] = 4; @!a }
}
is-deeply B.new.store, [8, 2], 'a private array attribute';

{
    my multi sub postcircumfix:<{ }>(%t, Str:D $k, $v) { %t.ASSIGN-KEY("n$k", $v) }
    my %h;
    %h<a> = 1;
    my $k = 'b';
    %h{$k} = 2;
    is-deeply %h, {na => 1, nb => 2}, 'a store into a hash';
    my %n = a => {b => 1};
    %n<a><b> = 4;
    is-deeply %n<a>, {b => 1, nb => 4}, 'a nested key';
}

{
    my multi sub postcircumfix:<[ ]>(@t, Int:D $i, Str:D $v) { @t.ASSIGN-POS($i, "s$v") }
    my @a;
    @a[0] = 3;
    @a[1] = 'x';
    is-deeply @a, [3, 'sx'], 'a value the candidate does not take is stored by CORE';
}

{
    my multi sub postcircumfix:<[ ]>(@t, Int:D $i, $v) { die 'refused' }
    my @a = 1, 2;
    throws-like { @a[0] = 5 }, X::AdHoc, message => 'refused', 'an exception of the candidate';
    is-deeply @a, [1, 2], 'leaves the array alone';
}

# `ASSIGN-POS` on an element that a variable is bound to.
{
    my @a = 1, 2;
    my $r := @a[0];
    @a.ASSIGN-POS(0, 6);
    is $r, 6, 'ASSIGN-POS stores into the container an alias holds';
    my Int $x = 5;
    @a[1] := $x;
    throws-like { @a.ASSIGN-POS(1, 's') }, X::TypeCheck::Assignment, 'which checks its own type';
    is $x, 5, 'and keeps its value';
    my $d is default(9) = 5;
    @a[1] := $d;
    @a.ASSIGN-POS(1, Nil);
    is $d, 9, 'and has its own default';
    is @a[1], 9, 'which the array shows';
}

# CORE's own assignment form, called by name.
{
    my &core = &postcircumfix:<[ ]>;
    my @a = <a b c>;
    core(@a, 1.5, 7);
    core(@a, '2', 8);
    is @a.join(','), 'a,7,8', 'an index that is no Int names the element its Int does';
    core(@a, *-1, 9);
    is @a.join(','), 'a,7,9', 'a counting index is computed';
}
