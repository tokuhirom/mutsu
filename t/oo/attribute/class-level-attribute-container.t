use Test;

# `my $.x` in a class is a container with a type and a default (#24179).

plan 36;

# The value of `c`, or the name of the exception it throws.
sub e(&c) { my $r = try c(); $! ?? $!.^name !! $r }

is (e({ my @o; class C { my $.i }; C.i = 3; C.i = Nil; @o.push((C.i.raku).gist); @o.join("|") })).raku,
    Q｢"Any"｣;
is (e({ my @o; class C2 { my $.i }; @o.push((C2.i.raku).gist); @o.join("|") })).raku,
    Q｢"Any"｣;
is (e({ my @o; class C3 { my Int $.i }; C3.i = 3; C3.i = Nil; @o.push((C3.i.raku).gist); @o.join("|") })).raku,
    Q｢"Int"｣;
is (e({ my @o; class C4 { my Int $.i }; C4.i = 'x'; @o.join("|") })).raku,
    Q｢"X::TypeCheck::Assignment"｣;
is (e({ my @o; class C5 { my $.i = 4 }; C5.i = Nil; @o.push((C5.i.raku).gist); @o.join("|") })).raku,
    Q｢"Any"｣;
is (e({ my @o; class C6 { our $.i }; C6.i = 3; C6.i = Nil; @o.push((C6.i.raku).gist); @o.join("|") })).raku,
    Q｢"Any"｣;
is (e({ my @o; class C8 { my @.i }; C8.i = 1,2; C8.i[0] = Nil; @o.push((C8.i.raku).gist); @o.join("|") })).raku,
    Q｢"[Any, 2]"｣;
is (e({ my @o; class A1 { my Int $.i; method s { $.i = 'x' } }; A1.s; @o.push((A1.i).gist); @o.join("|") })).raku,
    Q｢"X::TypeCheck::Assignment"｣;
is (e({ my @o; class A2 { my $.i = 1 }; A2.i++; @o.push((A2.i).gist); @o.join("|") })).raku,
    Q｢"2"｣;
is (e({ my @o; class A3 { my $.i = 1 }; my $r := A3.i; $r = 4; @o.push((A3.i).gist); @o.join("|") })).raku,
    Q｢"4"｣;
is (e({ my @o; class A4 { my $.i = 1 }; A4.i += 5; @o.push((A4.i).gist); @o.join("|") })).raku,
    Q｢"6"｣;
is (e({ my @o; class A5 { my $.i = 1; method s { $.i = Nil; } }; A5.s; @o.push((A5.i.raku).gist); @o.join("|") })).raku,
    Q｢"Any"｣;
is (e({ my @o; class A6 { my int $.i }; @o.push((A6.i.raku).gist); @o.join("|") })).raku,
    Q｢"0"｣;
is (e({ my @o; class A7 { my Int $.i = 'x' }; @o.push((A7.i).gist); @o.join("|") })).raku,
    Q｢"X::TypeCheck::Assignment"｣;
is (e({ my @o; role R8 { my $.i }; class A8 does R8 { }; @o.push((A8.i.raku).gist); A8.i = 3; @o.push((A8.i).gist); @o.join("|") })).raku,
    Q｢"Any|3"｣;
is (e({ my @o; role R9 { my Int $.i }; class A9 does R9 { }; @o.push((A9.i.raku).gist); A9.i = 'x'; @o.join("|") })).raku,
    Q｢"X::TypeCheck::Assignment"｣;
is (e({ my @o; role R10 { my $.i = 4 }; @o.push((R10.i).gist); @o.join("|") })).raku,
    Q｢"4"｣;
is (e({ my @o; class A11 { my $.i = 4 }; class B11 is A11 { }; B11.i = 5; @o.push((A11.i).gist); @o.join("|") })).raku,
    Q｢"5"｣;
is (e({ my @o; class A12 { my $.i }; @o.push((A12.new.i.raku).gist); A12.new.i = 4; @o.push((A12.i).gist); @o.join("|") })).raku,
    Q｢"Any|4"｣;
is (e({ my @o; class A13 { my $.i = (1,2,3) }; @o.push((A13.i.elems).gist); @o.push((A13.i.raku).gist); @o.join("|") })).raku,
    Q｢"3|\$(1, 2, 3)"｣;
is (e({ my @o; class A14 { my $.i = [1,2,3] }; A14.i.push(4); @o.push((A14.i.raku).gist); A14.i[0] = 9; @o.push((A14.i).gist); @o.join("|") })).raku,
    Q｢"\$[1, 2, 3, 4]|[9 2 3 4]"｣;
is (e({ my @o; class A15 { my $.i }; A15.i<a> = 3; @o.push((A15.i.raku).gist); @o.join("|") })).raku,
    Q｢"\$\{:a(3)}"｣;
is (e({ my @o; class A16 { my $.i }; A16.i.push(3); @o.push((A16.i.raku).gist); @o.join("|") })).raku,
    Q｢"\$[3]"｣;
is (e({ my @o; class A17 { my $.i = Nil }; @o.push((A17.i.raku).gist); @o.join("|") })).raku,
    Q｢"Any"｣;
is (e({ my @o; class A18 { my Str $.i is default('q') }; @o.push((A18.i).gist); A18.i = 'z'; A18.i = Nil; @o.push((A18.i).gist); @o.join("|") })).raku,
    Q｢"q|q"｣;
is (e({ my @o; class A19 { my %.i is default(3) }; @o.push((A19.i<x>).gist); @o.join("|") })).raku,
    Q｢"3"｣;
is (e({ my @o; class A20 { my $.i = 3; method g { $.i } }; @o.push((A20.g + 1).gist); @o.join("|") })).raku,
    Q｢"4"｣;
is (e({ my @o; class A21 { my Int:D $.i = 3 }; A21.i = Int; @o.join("|") })).raku,
    Q｢"X::TypeCheck::Assignment"｣;
is (e({ my @o; class A22 { my $.i of Int; }; @o.push((A22.i.raku).gist); @o.join("|") })).raku,
    Q｢"Int"｣;
is (e({ my @o; class A23 { my @.i of Int is default(3); }; @o.push((A23.i[4]).gist); @o.join("|") })).raku,
    Q｢"3"｣;
is (e({ my @o; class A24 { my $.i = 3; }; for ^3 { A24.i--; }; @o.push((A24.i).gist); @o.join("|") })).raku,
    Q｢"0"｣;
is (e({ my @o; class D { my $.j is default(3) }; @o.push((D.j).gist); @o.join("|") })).raku,
    Q｢"3"｣;
is (e({ my @o; class D2 { my $.j is default(3) = 4 }; @o.push((D2.j).gist); D2.j = Nil; @o.push((D2.j).gist); @o.join("|") })).raku,
    Q｢"4|3"｣;
is (e({ my @o; class D3 { my Int $.j is default(3); }; @o.push((D3.j).gist); @o.join("|") })).raku,
    Q｢"3"｣;
is (e({ my @o; class D4 { our $.j is default(3); }; @o.push((D4.j).gist); @o.join("|") })).raku,
    Q｢"3"｣;
is (e({ my @o; class D5 { my @.j is default(3); }; @o.push((D5.j[2]).gist); @o.join("|") })).raku,
    Q｢"3"｣;
