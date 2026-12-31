use Test;

# A `.map`, `.grep` or `gather` that is stored in a container has not run yet:
# it runs when somebody reads it, wherever it is stored.

plan 47;

my @a = 1, 2, 3;
my $ran;
sub counting { $ran = 0; @a.map({ $ran++; $_ * 2 }) }

{
    my class A { has $.x is rw; has @.l is rw }
    my $o = A.new;
    $o.x = counting;
    is $ran, 0, '$o.x = SEQ does not run it';
    is $o.x.elems, 3, 'a read does';
    is $ran, 3, 'once for each element';
    $o.x = @a.grep({ $ran++; True });
    is $ran, 3, 'nor does it run a .grep';
    $o.l = counting;
    is $ran, 3, 'an array attribute reads it';
    is-deeply $o.l, [2, 4, 6], 'and holds its elements';
}
{
    my $x = [counting, 1];
    is $ran, 0, '[SEQ, 1] does not run it';
    is $x[0].elems, 3, 'the element has its elements';
    my $y = [counting];
    is $ran, 3, '[SEQ] lists it';
    is $y.elems, 3, 'as three elements';
    my @i = $(counting);
    is $ran, 0, '@i = $(SEQ) does not run it';
    is @i.elems, 1, 'and holds one element';
    my %h = a => counting;
    is $ran, 0, 'nor does a hash';
    is %h<a>.elems, 3, 'which has it as a value';
}
{
    my $before;
    sub one(*@r) { $before = $ran; @r.elems }
    is one($(counting)), 1, 'an itemized one is one argument of *@r';
    is $before, 0, 'unread';
    is one(counting), 3, 'another one is flattened';
    is $before, 3, 'which reads it';
    sub plus(+@r) { @r.elems }
    my $list = (1, 2).map(* + 1).list;
    is plus($list), 1, 'an itemized List over a Seq is one argument of +@r';
}

# Code that reads the elements of a list runs a Seq among them.
sub seqs { [(1, 2).map(* + 1), 1] }
sub gathers { [(gather { take 4; take 5 }), 1] }
{
    is-deeply seqs()».elems.List, (2, 1), '».elems of a .map';
    is-deeply gathers()».elems.List, (2, 1), '».elems of a gather';
    my $s = (1, 2, 3).map(* + 1);
    is-deeply ($s, 1)».elems.List, (3, 1), '».elems of a variable';
    is gathers()».Str.raku, '[("4", "5"), "1"]', '».Str';
    is (-«gathers()).raku, '[(-4, -5), -1]', 'prefix hyper';
    is seqs()[0;1], 3, 'a subscript of two dimensions';
    is seqs()[*;0].join(' '), '2 1', 'and a slice of one';
}
{
    is-deeply seqs().hash, { '2 3' => 1 }, '.hash';
    my %h = seqs();
    is-deeply %h, { '2 3' => 1 }, 'an assignment to a hash';
    is-deeply %(gathers()), { '4 5' => 1 }, '%(...)';
}
{
    is gathers()[0] cmp 1, More, 'a gather cmp a number';
    is 1 cmp gathers()[0], Less, 'and the other way round';
    nok gathers()[0] before 1, 'before';
}
{
    my $s = (1, 2).Seq;
    is ($s, 1).Set.elems, 2, 'an itemized Seq is one element of a Set';
    is ($s, 1).Bag.elems, 2, 'of a Bag';
    is ($s, 1).Mix.elems, 2, 'and of a Mix';
    is Set.new($s).elems, 1, 'also alone in Set.new';
    is ($s,).Set.elems, 1, 'and in a list of one';
    is ((1, 2).Seq, 3).Set.elems, 3, 'another one is flattened';
    is (($s, 1) (|) (5,)).elems, 3, 'in a set operator';
}
{
    my $s = (1, 2).map({ $_ });
    my %h;
    %h{($s, 3)} = 5, 6;
    is-deeply %h, { '1 2' => 5, '3' => 6 }, 'a key of a slice';
    my @b = 1, 2, 3, 4;
    my $i = [(1, 2).map({ $_ }), 3];
    is @b[@$i].join(' '), '3 4', 'an index of a slice is the number of its elements';
    @b[@$i] = 7, 8;
    is @b.join(' '), '1 2 7 8', 'also when it is assigned';
}
{
    my $x = [(1, 2).map(* + 1).list, 1];
    is $x[0].Int, 2, '.Int of a List over a Seq';
    is $x.map({ .Numeric }).join(' '), '2 1', 'and .Numeric';
    is $x[0].Real, 2, 'and .Real';
}
{
    my $x = [0, (gather { my $i = 0; loop { take $i++ } })];
    is $x[1][3], 3, 'an endless gather in an array can be read';
    is $x[1;2], 2, 'also by two subscripts';
}
