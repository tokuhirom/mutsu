use Test;

plan 13;

sub at(@p, $k) is rw { @p[$k] }

# A missing element on the right is read, not shared.
{
    my @a = 1, 2;
    my %t;
    (at(@a, 0), at(@a, 1)) = (%t<z>, 5);
    @a[0] = 7;
    is-deeply %t, {}, 'a missing entry stays missing';
    my @i;
    (at(@a, 0), at(@a, 1)) = (@i[3], 5);
    @a[0] = 7;
    is-deeply @i, [], 'and so does a missing element';
    is-deeply @a, [7, 5], 'the targets have their own values';
}

# A slice assignment stores through the containers names are bound to.
{
    my %h = b => 0;
    my $q := %h<b>;
    %h<a b> = 1, [2];
    is-deeply $q, $[2], 'the bound name sees the value';
    $q = 9;
    is-deeply %h, {a => 1, b => 9}, '... and stays bound';
}
{
    my @a = 1, 2;
    my %h = b => 0;
    my $q := %h<b>;
    %h<a b> = 1, @a;
    $q = 9;
    is-deeply %h, {a => 1, b => 9}, 'an Array from a variable';
    is-deeply @a, [1, 2], '... which stays as it is';
}

# A native variable in a list assignment holds no type object.
{
    my $s;
    my int $i = 1;
    my num $n = 1e0;
    my str $t = 'a';
    dies-ok { ($s, $i) = 1, Int }, 'int';
    dies-ok { ($s, $n) = 1, Num }, 'num';
    dies-ok { ($s, $t) = 1, Str }, 'str';
    ($s, $i) = 1, 2;
    is $i, 2, 'a value is stored';
}
{
    my int $i = 1;
    my $r := $i;
    dies-ok { $r = Int }, 'the same through another name of the variable';
    my int @a = 1, 2;
    my $e := @a[0];
    dies-ok { $e = Int }, '... and of a native element';
}
