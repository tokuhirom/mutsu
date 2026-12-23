use Test;

# A chained `[0]` over a defined scalar element is the element's own container,
# in a typed `Array`/`Hash` as in an untyped one; and `:=` into an element of a
# coercion type binds the converted value.

plan 31;

sub message(&code) { my $m = 'lived'; { code(); CATCH { default { $m = .message } } }; $m }

{
    my Int %h = a => 1;
    %h<a>[0] = 3;
    is-deeply %h<a>, 3, '%h<a>[0] = v stores the entry of a typed hash';
    %h<a>[0]++;
    is-deeply %h<a>, 4, '... and ++ does';
    %h<a>[0] += 4;
    is-deeply %h<a>, 8, '... and += does';
    is message({ %h<a>[0] = "x" }),
        'Type check failed for an element of %h; expected Int but got Str ("x")',
        '... which checks the type';
    is message({ %h<a>[1] = 3 }), 'Index out of range. Is: 1, should be in 0..0',
        '... and refuses another index';
    is-deeply %h<a>, 8, '... leaving the entry alone';
}
{
    my Int @a = 1;
    is-deeply (@a[0][0] = 3), 3, '@a[0][0] = v answers the value';
    is-deeply @a[0], 3, '... and stores the element of a typed array';
    @a[0][0][0] = 5;
    is-deeply @a[0], 5, '... through a deeper chain too';
    my int @n = 1;
    @n[0][0] = 3;
    is @n[0], 3, 'a native array too';
}
{
    my %h{Any};
    my $k = 3;
    %h{$k} = 1;
    %h{$k}[0] = 4;
    is %h{$k}, 4, 'an object hash too';
    class A {
        has Int @.a = 1;
        has Int %.h = b => 1;
        method f { @!a[0][0] = 7; %!h<b>[0] = 8; "@!a[0] %!h<b>" }
    }
    is A.new.f, '7 8', 'typed attributes too';
    my $x = 1;
    my @b;
    @b[0] := $x;
    @b[0][0] = 5;
    is $x, 5, 'a bound element writes its variable';
}
{
    my %b is BagHash = <a a>;
    %b<a>[0] = 5;
    is %b<a>, 5, 'the weight of a BagHash';
    my @l := (1, 2);
    is message({ @l[0][0] = 5 }), 'Cannot modify an immutable Int (1)', 'not of a List';
    is-deeply @l, (1, 2), '... which is unchanged';
    my %m := Map.new((a => 1));
    is message({ %m<a>[0] = 5 }), 'Cannot modify an immutable Int (1)', 'nor of a Map';
    my @a = 1;
    throws-like { @a[0][0] := 3 }, X::Bind, 'and it cannot be bound';
}
{
    my Int() @a;
    @a[0] := "4";
    is-deeply @a[0], 4, ':= into an Int() array binds the converted value';
    my $x = "5";
    @a[1] := $x;
    is-deeply @a[1], 5, '... of a variable too';
    $x = 6;
    is-deeply @a[1], 5, '... which it is no alias of';
    is-deeply $x, 6, '... nor changes';
    my Int $y = 7;
    @a[2] := $y;
    $y = 8;
    is-deeply @a[2], 8, 'a value of the type already is aliased';
    my Int() %h;
    %h<a> := "4";
    is-deeply %h<a>, 4, 'a hash too';
}
{
    my Int:D %h;
    my $hint = '(perhaps Nil was assigned to a :D which had no default?)';
    is message({ %h<a> = Nil }),
        "Type check failed for an element of \%h; expected Int:D but got Int (Int) $hint",
        'Nil into an Int:D hash';
    my Int:D @a = 1, 2;
    is message({ @a[0] = Nil }),
        "Type check failed for an element of \@a; expected Int:D but got Int (Int) $hint",
        '... and an Int:D array';
    is-deeply @a[0], 1, '... which keeps its element';
}
{
    my Str %h = a => "q";
    %h<a>[0] ~= "z";
    is %h<a>, 'qz', 'a ~= through [0]';
    my @p = (a => 1),;
    @p[0][0] = 5;
    is-deeply @p[0], 5, 'a Pair element';
    my @r = [1, 2],;
    @r[0][0] = 5;
    is-deeply @r[0], $[5, 2], 'an Array element is indexed';
    my Int @u;
    dies-ok { @u[0][0] = 1 }, 'a missing typed element is not made a container';
}
