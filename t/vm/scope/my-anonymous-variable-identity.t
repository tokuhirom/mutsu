use Test;

# Each `my $`, `my @` and `my %` makes a variable of its own.

plan 34;

{
    my $a := my $ = 1;
    my $b := my $ = 2;
    is "$a $b", '1 2', 'two bound `my $`';
    $a = 5;
    is "$a $b", '5 2', 'a write reaches one of them';
}
{
    my $a; my $b;
    $a := my $; $b := my $;
    $a = 1; $b = 2;
    is "$a $b", '1 2', 'declared without a value';
}
{
    my $a; my $b;
    $a := my Int $ = 3; $b := my Str $ = 'x';
    is "$a $b", '3 x', 'typed ones';
    dies-ok { $a = 'k' }, 'and the first keeps its type';
    dies-ok { $b = 4 }, 'as does the second';
}
{
    my $a; my $b;
    { $a := my $ = 1 }
    { $b := my $ = 2 }
    is "$a $b", '1 2', 'in blocks';
}
{
    my @k;
    for 1..3 { my $x; $x := my $ = $_; @k.push: { $x } }
    is @k.map({ $_() }).join(' '), '1 2 3', 'a loop makes one on each pass';
}
{
    my $a; my $b;
    $a := my @ = 1, 2; $b := my @ = 3;
    is-deeply $a, [1, 2], 'the first `my @`';
    is-deeply $b, [3], 'the second';
    my @a; my @b;
    @a := my @ = 1, 2; @b := my @ = 3;
    @a.push(9);
    is-deeply (@a, @b), ([1, 2, 9], [3]), 'bound to arrays';
}
{
    my %a; my %b;
    %a := my % = a => 2; %b := my % = b => 3;
    is-deeply (%a, %b), ({ a => 2 }, { b => 3 }), 'bound to hashes';
}
{
    my $a; $a := my $ = 1;
    my $c := $a;
    $a := my $ = 2;
    is "$c $a", '1 2', 'a second name keeps the first variable';
    $c = 7;
    is "$c $a", '7 2', 'and writes it';
}
{
    sub g { my $x; $x := my $ = 4; $x }
    my $a; $a := my $ = 1;
    g();
    is $a, 1, 'a called sub has its own';
}
{
    our $anon-a; our $anon-b;
    $anon-a := my $ = 1; $anon-b := my $ = 2;
    is "$anon-a $anon-b", '1 2', 'bound to package variables';
}
{
    sub f($x is rw, $y is rw) { $x = 5; "$x $y" }
    is f(my $ = 1, my $ = 2), '5 2', 'as `is rw` arguments';
    my $p = \(my $ = 1, my $ = 2);
    $p[0] = 5;
    is $p.list.join(' '), '5 2', 'in a Capture';
    my $c = (my $ = 3, my $ = 4);
    $c[0] = 7;
    is "$c[0] $c[1]", '7 4', 'in a List';
}
{
    my $p = a => my $ = 3;
    $p.value = 9;
    is $p.value, 9, 'the value of a Pair';
    my $t = a => my Int $ = 3;
    dies-ok { $t.value = 'k' }, 'typed';
    my $q = Pair.new('k', my $ = 1);
    $q.value = 2;
    is $q.value, 2, 'and through Pair.new';
}
{
    if (my $ = 3) -> $x is rw { $x = 5; is $x, 5, 'given to a block that writes it' }
    with my $ = 3 { $_ = 5; is $_, 5, 'and as a topic' }
}
{
    my $a := my $ is default(4);
    is $a, 4, 'with a default';
    $a = 3; $a = Nil;
    is $a, 4, 'which a Nil brings back';
}
{
    sub counted { (state $ = 5)++ }
    counted; counted;
    is counted(), 7, '`state $` lives on';
    sub held { my $x := state @; $x.push(1); $x }
    held;
    is held().elems, 2, 'as does `state @`';
}
{
    like (my $ = 3).VAR.name, /^ '$ANON_VAR_' \d+ $/, 'the name of a scalar';
    like (my @).name, /^ '@ANON_VAR_' \d+ $/, 'of an array';
    isnt (my @).name, (my @).name, 'no two are the same';
    is (my $x = 3).VAR.name, '$x', 'a named one keeps its name';
}
{
    throws-like 'our $ = 3', X::Comp, 'an `our` one is refused',
        message => /"Cannot declare an anonymous 'our' scoped variable"/;
    lives-ok { EVAL 'my $ = 3; my $ = 4; my @ = 1; my @ = 2; 5' }, 'declared twice in one scope';
}
