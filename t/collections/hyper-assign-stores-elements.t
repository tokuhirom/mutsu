use Test;

# A hyper assignment assigns each element, so that another holder of the
# array sees it, and refuses an element that is no container (#24956).

plan 27;

{
    my $a = [1, 2];
    my $q = $a;
    $a >>+=>> 1;
    is-deeply $q, [2, 3], '$a >>+=>> 1 reaches the shared array';
    $a <<+=<< (1, 1);
    is-deeply $q, [3, 4], '$a <<+=<< (...) reaches the shared array';
    $a>>.=succ;
    is-deeply $q, [4, 5], '$a>>.=method reaches the shared array';
    $a[0] = 9;
    is-deeply $q, [4, 5], 'and leaves a new array in the variable';
}
{
    my $h = {a => 1};
    my $q = $h;
    $h >>+=>> 2;
    $h>>.=succ;
    is-deeply $q, {a => 4}, 'and so for a hash in a scalar';
}
{
    my @a = [1, 2], [3, 4];
    my $q = @a[0];
    @a>>.succ;
    @a[0][0] = 9;
    is-deeply $q, [9, 2], 'a hyper method call does not replace a nested array';
    @a >>+=>> 1;
    is-deeply $q, [10, 3], '>>+=>> assigns the elements of a nested array';
    @a>>.=succ;
    is-deeply $q, [11, 4], 'and so does >>.=';
}
{
    my %h = a => [1];
    my $q = %h<a>;
    %h>>.succ;
    %h<a>[0] = 5;
    is-deeply $q, [5], 'nor does the call replace one in a hash';
}
{
    my @a = 1, 2;
    my $r := @a[0];
    @a >>+=>> 1;
    is $r, 2, 'a bound element is assigned';
    $r = 9;
    is-deeply @a, [9, 3], 'and stays bound';
}
{
    my ($x, $y) = 1, 2;
    my $l = ($x, $y);
    $l>>.=succ;
    is "$x $y", '2 3', 'the variables of a List are assigned';
}
{
    my $l = (1, 2);
    dies-ok { $l >>+=>> 1 }, 'the values of a List are refused';
    dies-ok { $l>>.=succ }, 'by >>.= too';
    is-deeply $l, (1, 2), 'and stay';
    my $r = 1..3;
    dies-ok { $r >>+=>> 1 }, 'the values of a Range are refused';
    is-deeply $r, 1..3, 'and stay';
    my $n = 6;
    dies-ok { $n>>.=succ }, 'a plain number holds no container';
    is $n, 6, 'and stays';
    dies-ok { (-> $p { $p>>.=succ })(5) }, 'a readonly parameter is refused';
}
{
    my %h = a => 1, b => 2;
    %h <<+=>> {c => 1};
    is-deeply %h, (my % = a => 1, b => 2), 'entries the result does not name stay'
        or diag %h.raku;
    %h >>+=<< {c => 1};
    is-deeply %h, (my % = a => 1, b => 2, c => 1), 'and new keys are added'
        or diag %h.raku;
}
{
    my @a = [2, 1], [4, 3];
    my $q = @a[0];
    @a>>.=reverse;
    is-deeply $q, [2, 1], 'the answer of a nodal method replaces the element';
    is @a[0].join(','), '1,2', 'with the whole answer';
}
{
    my @a[2;2] = (1, 2), (3, 4);
    @a >>+=>> 1;
    is @a[1;1], 5, 'a shaped array keeps its shape';
}
{
    my $*d = [1, 2];
    my $q = $*d;
    $*d >>+=>> 1;
    is-deeply $q, [2, 3], 'a dynamic variable shares its array';
}
{
    my @r;
    for [1, 2], [3, 4] { $_>>.=succ; @r.push: .join(',') }
    is-deeply @r, ['2,3', '4,5'], 'the topic of a loop is assigned';
}
