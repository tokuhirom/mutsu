use Test;

# `X`, `Z`, `zip`, `cross` and `for` over objects that iterate (#24804).
plan 4;

subtest 'X and Z read an Iterable object through its iterator', {
    plan 10;
    {
        my class I does Iterable { method iterator { (1,2,3).iterator } };
        is ((1,2) X I.new).raku, '((1, 1), (1, 2), (1, 3), (2, 1), (2, 2), (2, 3)).Seq', Q⟦class I does Iterable { method iterator { (1,2,3).iterator } }⟧;
    }
    {
        my class I does Iterable { method iterator { (1,2,3).iterator } };
        is (I.new Z I.new).raku, '((1, 1), (2, 2), (3, 3)).Seq', Q⟦class I does Iterable { method iterator { (1,2,3).iterator } }⟧;
    }
    {
        my class I does Iterable { method iterator { (1,2,3).iterator } };
        is ((1,2) X~ I.new).raku, '("11", "12", "13", "21", "22", "23").Seq', Q⟦class I does Iterable { method iterator { (1,2,3).iterator } }⟧;
    }
    {
        my class I does Iterable { method iterator { (1,2,3).iterator } };
        is ((1,2) Z+ I.new).raku, '(2, 4).Seq', Q⟦class I does Iterable { method iterator { (1,2,3).iterator } }⟧;
    }
    {
        my class I does Iterable { method iterator { (1,2,3).iterator } };
        is (I.new X (1,2) X I.new).elems, '18', Q⟦class I does Iterable { method iterator { (1,2,3).iterator } }⟧;
    }
    {
        my class I does Iterable { method iterator { (1,2,3).iterator } };
        is ([Z+] (1,2), I.new).raku, '(2, 4).Seq', Q⟦class I does Iterable { method iterator { (1,2,3).iterator } }⟧;
    }
    {
        my class I does Iterable { method iterator { (1,2,3).iterator } };
        is ((1,2) RX I.new).raku, '((1, 1), (1, 2), (2, 1), (2, 2), (3, 1), (3, 2)).Seq', Q⟦class I does Iterable { method iterator { (1,2,3).iterator } }⟧;
    }
    {
        my class I does Iterable { method iterator { (1,2,3).iterator } };
        is ((1,2) RZ- I.new).raku, '(0, 0).Seq', Q⟦class I does Iterable { method iterator { (1,2,3).iterator } }⟧;
    }
    {
        my class I does Iterable { method iterator { (1,2,3).iterator } };
        my $o = I.new;
        is ((1,2) X $o).elems, '2', Q⟦class I does Iterable { method iterator { (1,2,3).iterator } }; my $o = I.new⟧;
    }
    {
        my class I does Iterable { method iterator { (1,2,3).iterator } };
        my @r = (1,2) X I.new;
        is @r.elems, '6', Q⟦class I does Iterable { method iterator { (1,2,3).iterator } }; my @r = (1,2) X I.new⟧;
    }
};

subtest 'an iterator without an end is read as far as needed', {
    plan 9;
    {
        my class I does Iterable { method iterator { (1...*).iterator } };
        is ((1,2) X I.new)[^4].raku, '((1, 1), (1, 2), (1, 3), (1, 4))', Q⟦class I does Iterable { method iterator { (1...*).iterator } }⟧;
    }
    {
        my class I does Iterable { method iterator { (1...*).iterator } };
        is ((1,2) Z I.new).raku, '((1, 1), (2, 2)).Seq', Q⟦class I does Iterable { method iterator { (1...*).iterator } }⟧;
    }
    {
        my class I does Iterable { method iterator { (1...*).iterator } };
        is zip((1,2), I.new).raku, '((1, 1), (2, 2)).Seq', Q⟦class I does Iterable { method iterator { (1...*).iterator } }⟧;
    }
    {
        my class I does Iterable { method iterator { (1...*).iterator } };
        is cross((1,2), I.new)[^3].raku, '((1, 1), (1, 2), (1, 3))', Q⟦class I does Iterable { method iterator { (1...*).iterator } }⟧;
    }
    {
        my class C does Iterator { has $!n = 0;
        method pull-one { ++$!n } };
        is ((1,2) Z Seq.new(C.new)).raku, '((1, 1), (2, 2)).Seq', Q⟦class C does Iterator { has $!n = 0; method pull-one { ++$!n } }⟧;
    }
    {
        my class C does Iterator { has $!n = 0;
        method pull-one { ++$!n } };
        is roundrobin((1,2), Seq.new(C.new))[^3].raku, '((1, 1), (2, 2), (3,))', Q⟦class C does Iterator { has $!n = 0; method pull-one { ++$!n } }⟧;
    }
    {
        my class C does Iterator { has $!n = 0;
        method pull-one { ++$!n } };
        is flat(1, Seq.new(C.new)).head(3).raku, '(1, 1, 2).Seq', Q⟦class C does Iterator { has $!n = 0; method pull-one { ++$!n } }⟧;
    }
    {
        my class C does Iterator { has $!n = 0;
        method pull-one { ++$!n } };
        my class I does Iterable { method iterator { C.new } };
        my @l;
        for I.new { last if $_ > 3; @l.push($_) };
        is @l.raku, '[1, 2, 3]', Q⟦class C does Iterator { has $!n = 0; method pull-one { ++$!n } }; class I does Iterable { method iterator { C.new } }; my @l; for I.new { last if $_ > 3; @l.push($_) }⟧;
    }
    {
        my class C does Iterator { has $!n = 0;
        method pull-one { ++$!n } };
        my class I does Iterable { method iterator { C.new } };
        my @l;
        for I.new -> $a, $b { last if $a > 3; @l.push($a + $b) };
        is @l.raku, '[3, 7]', Q⟦class C does Iterator { has $!n = 0; method pull-one { ++$!n } }; class I does Iterable { method iterator { C.new } }; my @l; for I.new -> $a, $b { last if $a > 3; @l.push($a + $b) }⟧;
    }
};

subtest 'Seq.new as an operand', {
    plan 3;
    {
        my $i = (1,2,3).iterator;
        is ((1,2) Z Seq.new($i)).raku, '((1, 1), (2, 2)).Seq', Q⟦my $i = (1,2,3).iterator⟧;
    }
    {
        my $i = (1,2,3).iterator;
        is cross((1,2), Seq.new($i)).raku, '((1, 1), (1, 2), (1, 3), (2, 1), (2, 2), (2, 3)).Seq', Q⟦my $i = (1,2,3).iterator⟧;
    }
    {
        my $s = Seq.new((1,2,3).iterator);
        my $r = ((1,2) Z $s<>).List;
        try { $s.elems };
        is $!.^name, 'X::Seq::Consumed', Q⟦my $s = Seq.new((1,2,3).iterator); my $r = ((1,2) Z $s<>).List; try { $s.elems }⟧;
    }
};

subtest 'an object in a $ is one item', {
    plan 3;
    {
        my class I is Array { };
        my $o = I.new(7,8);
        is ((1,2) Z~ $o).raku, '("17 8",).Seq', Q⟦class I is Array { }; my $o = I.new(7,8)⟧;
    }
    {
        my class I is Array { method Str { "S" } };
        my $o = I.new(7,8);
        is (1 Z~ $o).raku, '("1S",).Seq', Q⟦class I is Array { method Str { "S" } }; my $o = I.new(7,8)⟧;
    }
    {
        my class I does Iterable { method iterator { (1,2,3).iterator } };
        my $o = I.new;
        is so any($o) === $o, 'True', Q⟦class I does Iterable { method iterator { (1,2,3).iterator } }; my $o = I.new⟧;
    }
};
