use Test;

# A store through `*`, a computed range or a list subscript (#25125).

plan 42;

subtest 'a `*` stands for the keys the hash has now' => {
    plan 12;
    my %h = a => 1;
    %h{*} += 2;
    is-deeply %h, {a => 3}, '%h{*} += 2';
    %h{*} ~= 'x';
    is-deeply %h, {a => '3x'}, '%h{*} ~= "x"';
    %h{*} .= chop;
    is-deeply %h, {a => '3'}, '%h{*} .= chop';
    undefine %h{*};
    is-deeply %h, {a => Any}, 'undefine %h{*}';
    my %e;
    %e{*} += 2;
    is-deeply %e, {}, 'an empty hash has nothing to change';
    my %n = a => {b => 1};
    %n<a>{*} += 5;
    is-deeply %n, {a => {b => 6}}, 'below another subscript';
    my $s = {a => 1};
    $s{*} += 4;
    is-deeply $s, ${a => 5}, 'a hash in a scalar';
    my %o{Int} = 3 => 1;
    %o{*} += 4;
    is %o{3}, 5, 'a hash with typed keys';
    throws-like { my %p = a => 1; %p{*} = 5 }, Exception, 'a plain = still has no order';
    throws-like { my %p = a => 1; %p{*}.push(7) }, X::Immutable, '.push changes no List';
    throws-like { my %p = a => 1; %p{*}.append(7) }, X::Immutable, 'nor does .append';
    my %b is BagHash = <a>;
    my $v;
    (%b{*}, $v) = 5, 6;
    is-deeply (%b<a>, $v), (5, 6), 'a list assignment to a BagHash';
}

subtest 'a list of keys has no container to step' => {
    plan 4;
    my %h = a => 1;
    throws-like { %h{("a", "b")}++ }, X::Multi::NoMatch, '%h{("a", "b")}++';
    throws-like { %h{()}++ }, X::Multi::NoMatch, '%h{()}++';
    throws-like { ++%h{("a", "b")} }, X::Multi::NoMatch, '++%h{("a", "b")}';
    is-deeply %h, {a => 1}, 'the hash stays';
}

{
    my @c = 1, 2, 3, 4;
    @c[1..*-1][0] = 9;
    is-deeply @c, [1, 9, 3, 4], '@c[1..*-1][0] = 9';
}
{
    my @c = 1, 2, 3, 4;
    @c[2..*][0] = 9;
    is-deeply @c, [1, 2, 9, 4], '@c[2..*][0] = 9';
}
{
    my @c = 1, 2, 3, 4;
    @c[1..*-1][*-1] = 9;
    is-deeply @c, [1, 2, 3, 9], '@c[1..*-1][*-1] = 9';
}
{
    my @c = 1, 2, 3, 4;
    @c[1..*-1][0, 1] = 8, 9;
    is-deeply @c, [1, 8, 9, 4], '@c[1..*-1][0, 1] = 8, 9';
}
{
    my @c = 1, 2, 3, 4;
    @c[1..*-1][0] += 9;
    is-deeply @c, [1, 11, 3, 4], '@c[1..*-1][0] += 9';
}
{
    my @c = 1, 2, 3, 4;
    @c[1..*][0]++;
    is-deeply @c, [1, 3, 3, 4], '@c[1..*][0]++';
}
{
    my @c = [1, 2, 3],;
    @c[0][1..*-1][0] = 9;
    is-deeply @c, [[1, 9, 3],], 'below another subscript';
}
{
    my @c = 1, 2, 3, 4;
    my $from = 1..*-1;
    @c[$from][0] = 9;
    is-deeply @c, [1, 9, 3, 4], 'a closure in a variable';
}
{
    my @c[4] = 1, 2, 3, 4;
    @c[1..*-1][0] = 9;
    is @c[1], 9, 'a shaped array';
}
{
    my @c = 1, 2, 3, 4;
    throws-like { @c[2..*][5] = 9 }, X::Assignment::RO, 'past the end of the slice';
    is-deeply @c, [1, 2, 3, 4], 'and nothing is stored';
}
for (
    '1, 2'   => { my @c = 1, 2, 3, 4; my $r := @c[1, 2][0];    $r = 9; @c },
    '1..2'   => { my @c = 1, 2, 3, 4; my $r := @c[1..2][0];    $r = 9; @c },
    '1..*'   => { my @c = 1, 2, 3, 4; my $r := @c[1..*][0];    $r = 9; @c },
    '1..*-1' => { my @c = 1, 2, 3, 4; my $r := @c[1..*-1][0];  $r = 9; @c },
) -> (:key($name), :value(&bound)) {
    is-deeply bound(), [1, 9, 3, 4], "an element of \@c[$name] is a container";
}
{
    my @c = 1, 2, 3, 4;
    for @c[1..*-1][0, 1] { $_ = 9 }
    is-deeply @c, [1, 9, 9, 4], 'a loop over a slice of a slice';
}

sub set-it($x is rw) { $x = 12 }
{
    my @c = 1, 2, 3, 4;
    set-it(@c[1..*-1][1]);
    is-deeply @c, [1, 2, 12, 4], 'an `is rw` argument picked from a slice';
}
for 1.7, True, 3/2, '1' -> $at {
    my @c = 1, 2, 3;
    set-it(@c[$at]);
    is-deeply @c, [1, 12, 3], "an `is rw` argument at {$at.raku}";
}
{
    my %o{Int} = 1 => 1, 2 => 2;
    $_ = 3 for %o{1, 2};
    is-deeply (%o{1}, %o{2}), (3, 3), 'a loop over a slice of typed keys';
    for %o{1, 5} -> $x is rw { $x = 4 }
    is-deeply %o.keys.sort.List, (1, 2, 5), 'a missing key is stored as an Int';
    is-deeply (%o{1}, %o{5}), (4, 4), 'and gets the value';
    %o{1, 2}.map({ $_ = 6 });
    is-deeply (%o{1}, %o{2}), (6, 6), '.map of it';
}
{
    my @c = 1, 2, 3;
    @c[0, (1, 2)] Z= 5, 6;
    is-deeply @c, [5, 6, Any], 'Z= assigns a nested list whole';
    @c = 1, 2, 3;
    @c[(0, 1), 2] Z= 5, 6;
    is-deeply @c, [5, Any, 6], 'a nested list first';
}
{
    my %h = a => 1, b => 2;
    %h{'a', 'b'} := (7,);
    is-deeply %h<b>, Any, 'a bound hash slice without enough values';
    my %d is default(5) = b => 1;
    %d{'a', 'b'} := (7,);
    is-deeply %d<b>, 5, 'gives the default';
}
{
    my @c = 1, 2;
    my $gone := undefine @c;
    is-deeply $gone, [], 'undefine answers the emptied array';
    my %c = a => 1;
    my $none := undefine %c;
    is-deeply $none, {}, 'and the emptied hash';
}
{
    my Str @c = <a b c>;
    throws-like { @c.tail = 4 }, X::TypeCheck::Assignment, '.tail = of a wrong type';
    throws-like { @c.first = 4 }, X::TypeCheck::Assignment, '.first = of a wrong type';
    throws-like { @c.BIND-POS(1, 40) }, X::Multi::NoMatch, '.BIND-POS of a wrong type';
    throws-like { @c[1;0] = 5 }, X::TypeCheck::Assignment, '@c[1;0] = of a wrong type';
    is-deeply @c.List, <a b c>, 'nothing is stored';
    @c.head = Nil;
    is-deeply @c[0], Str, '.head = Nil gives the default';
}
{
    my Int @n = 1, 2;
    my int @i = 1, 2;
    my %k{Int} = 1 => 1;
    my &f = {
        @n»++;
        %k = 4 => 1;
        $_ = 4 for @i.values;
    }
    f();
    is-deeply @n, (my Int @ = 2, 3), 'a captured typed array keeps its type';
    is-deeply %k.keys.List, (4,), 'a captured hash keeps its key type';
    is @i.join(' '), '4 4', 'a captured native array is written through .values';
}
