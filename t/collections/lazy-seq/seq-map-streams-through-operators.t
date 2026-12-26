use Test;

# `Z`, `X` and the list routines read a `.map` nothing has read yet as their
# result is read (#24307).

plan 44;

my $n;
sub counted($to) { $n = 0; (1..$to).map({ $n++; $_ }) }

is-deeply (counted(20) Z 1..3).head(2).List, ((1, 1), (2, 2)), 'Z gives the rows';
is $n, 2, '... running the block for those only';
is-deeply (1..3 Z* counted(20)).List, (1, 4, 9), 'Z with an operator';
is $n, 4, '... reads one more element, as Rakudo does';
is-deeply (counted(20) X 1..2).head(2).List, ((1, 1), (1, 2)), 'X gives the rows';
ok $n < 3, '... running the block for those only';
is-deeply (counted(3) Z <a b c> Z 4..6).List, ((1, 'a', 4), (2, 'b', 5), (3, 'c', 6)), 'three operands';
is-deeply (counted(2) X~ <a b>).List, <1a 1b 2a 2b>, 'X with an operator';
is-deeply %(<a b> Z=> counted(5)), %(a => 1, b => 2), 'Z=> fills a hash';
is-deeply (counted(3) Z ()).List, (), 'an empty operand';
is-deeply (counted(2) Z 5).List, ((1, 5),), 'a single value';
is-deeply (counted(3) Z 1..*).elems, 3, 'an endless operand on the other side';
nok (counted(3) Z 1..*).is-lazy, '... and the rows are not lazy';

{
    my @order;
    for counted(3) Z 4..6 -> ($a, $b) { @order.push("$a$b$n") }
    is-deeply @order, ['141', '252', '363'], 'a loop and the block take turns';
}
{
    my @b = 1, 2, 3;
    for counted(3) Z @b -> ($x, $y is rw) { $y = $x * 10 }
    is-deeply @b, [10, 20, 30], 'the elements of an array can be written through a row';
}
{
    my $s := counted(2);
    my $r = ($s Z 1..2).List;
    throws-like { $s.List }, X::Seq::Consumed, 'the operand is consumed';
    is-deeply $r, ((1, 1), (2, 2)), '... and the rows are kept';
}
{
    my $rows = ((1..3).map({ die 'x' if $_ == 3; $_ }) Z 1..5);
    is-deeply $rows.head(2).List, ((1, 1), (2, 2)), 'a block that dies later is not reached';
}
{
    sub infix:<foo>($a, $b) { "$a|$b" }
    is-deeply (counted(2) Zfoo 4..5).List, ('1|4', '2|5'), 'an operator of the program';
}

is-deeply zip(counted(20), 1..3).head(2).List, ((1, 1), (2, 2)), 'zip';
is $n, 2, '... runs the block for the rows read';
is-deeply zip(counted(5), 1..3, :with(&[+])).List, (2, 4, 6), 'zip :with';
is-deeply cross(counted(2), <a b>, :with(&[~])).List, <1a 1b 2a 2b>, 'cross :with';
is-deeply roundrobin(counted(20), <a b>).head(3).List, ((1, 'a'), (2, 'b'), (3,)), 'roundrobin';
is $n, 3, '... runs the block for the rows read';
is-deeply roundrobin(counted(3), <a b>, :slip).List, (1, 'a', 2, 'b', 3), 'roundrobin :slip';
is-deeply flat(0, counted(20), 9).head(3).List, (0, 1, 2), 'flat';
is $n, 2, '... runs the block for the elements read';
is-deeply unique(counted(20)).head(2).List, (1, 2), 'unique';
is $n, 2, '... runs the block for the elements read';
is-deeply squish((1, 1, 2).map({ $n++; $_ })).List, (1, 2), 'squish';

# Read whole, the callbacks run in the same order, and no further.
{
    my @log;
    my @r = (1..5).map({ @log.push: $_; $_ }) Z 1..3;
    is-deeply @log, [1, 2, 3, 4], 'the round that ends a Z reads the .map too';
    @log = ();
    @r = (1..3).map({ @log.push: "a$_"; $_ }) Z (1..3).map({ @log.push: "b$_"; $_ });
    is @log.head(4).join(' '), 'a1 b1 a2 b2', 'two callbacks take turns';
    @log = ();
    @r = () X (1..3).map({ @log.push: $_; $_ });
    is @log.elems, 0, 'an empty first operand of X leaves the .map alone';
    @log = ();
    @r = zip((1..3).map({ @log.push: $_; $_ }), 1..2, :with({ @log.push: 'w'; $^a + $^b }));
    is @log.join(' '), '1 w 2 w 3', 'a :with callable runs between the reads';
}

# A whole read builds the rows at once (#24570).
{
    my @log;
    my sub logged(*@list) { @list.map({ @log.push: $_; $_ }) }
    my @r = logged(1, 2) X <a b> X (7, 8);
    is @r.elems, 8, 'X of three operands gives every row';
    is-deeply @r[3], (1, 'b', 8), '... the last operand fastest';
    @r = flat(logged(1, 2).map({ [$_, (3, 4)] }), [5, (6, 7)], $(8, 9));
    is-deeply @r, [1, $(3, 4), 2, $(3, 4), 5, $(6, 7), $(8, 9)], 'flat keeps the itemized lists';
    @r = <a b> X~ logged(1, 2);
    is-deeply @r, [<a1 a2 b1 b2>], 'X~ combines the rows';
    my %h = logged(<a b>) Z=> 1..2;
    is-deeply %h, {:1a, :2b}, 'Z=> fills a hash';
    @log = ();
    my \rows = logged(1..5) Z 1..3;
    is-deeply rows.cache[0], (1, 1), 'a row is read';
    is-deeply @log, [1], '... which runs the callback once';
    @r = rows;
    is-deeply @r, [(1, 1), (2, 2), (3, 3)], '... and then all of them';
    is-deeply @log, [1, 2, 3, 4], '... each element once';
}
