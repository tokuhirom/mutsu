use v6;
use Test;

# `also is TRAIT` in a body applies the trait the declaration's header can
# apply, whatever the declaration is and however its argument is written.

plan 45;

my @applied;
my %of-type;
multi sub trait_mod:<is>(Mu:U $type, :$rec!) { %of-type{$type.^name} = $rec.raku }
multi sub trait_mod:<is>(Routine $code, :$rec!) { @applied.push: $rec.raku }

sub applied(--> Str) { my $seen = @applied.join('|'); @applied = (); $seen }

# --- routines

{
    my $x = 1;
    sub f { also is rw; $x }
    f() = 5;
    is $x, 5, 'also is rw in a sub';
    ok &f.rw, 'the sub is rw';
}

{
    class Counter {
        has $.n = 1;
        method m { also is rw; $!n }
        submethod s { also is rw; $!n }
    }
    my $c = Counter.new;
    $c.m = 7;
    is $c.n, 7, 'also is rw in a method';
    $c.s = 8;
    is $c.n, 8, 'also is rw in a submethod';
}

{
    my $s = sub { also is rw; 3 };
    ok $s.rw, 'also is rw in an anonymous sub';
    is $s(), 3, '... which still runs';
    my $p = sub ($a) { also is rw; $a };
    ok $p.rw, 'also is rw in an anonymous sub with a signature';
    my $m = method { also is rw; 3 };
    ok $m.rw, 'also is rw in an anonymous method';
}

{
    multi g($x) { 1 }
    multi g($x) { also is default; 2 }
    is g(0), 2, 'also is default in a multi';
}

{
    sub f { my $a = 3; also is pure; $a }
    is f(), 3, 'an also statement between others is no value';
    sub r { also is raw; 3 }
    is r(), 3, 'also is raw';
    class N { method m { also is nodal; 3 } }
    is N.m, 3, 'also is nodal';
}

{
    BEGIN @applied = ();
    sub bare { also is rec; 1 }
    BEGIN is applied(), 'Bool::True', 'a user trait without an argument in a sub';
    sub paren { also is rec(1); 1 }
    BEGIN is applied(), '1', '... with a parenthesized argument';
    sub words { also is rec<a>; 1 }
    BEGIN is applied(), '"a"', '... with a word';
    sub items { also is rec[1, 2]; 1 }
    BEGIN is applied(), '$[1, 2]', '... with an array';
    sub pairs { also is rec{a => 1}; 1 }
    BEGIN is applied(), '${:a(1)}', '... with a hash';
    sub two { also is rec(1); also is rec(2); 1 }
    BEGIN is applied(), '1|2', 'two of them apply in order';
    is two(), 1, 'and the sub runs';
    class M { method m { also is rec(4); 1 } }
    BEGIN is applied(), '4', 'a user trait in a method';
    sub header is rec[1, 2] { 1 }
    BEGIN is applied(), '$[1, 2]', 'the header form takes an array too';
    sub hheader is rec{a => 1} { 1 }
    BEGIN is applied(), '${:a(1)}', '... and a hash';
}

# --- classes, roles and grammars

{
    class C1 { also is rec[1, 2] }
    class C2 is rec[1, 2] { }
    class C3 { also is rec{a => 1} }
    class C4 is rec{a => 1} { }
    class C5 { also is rec }
    class C6 { also is rec(3) }
    is %of-type<C1>, '$[1, 2]', 'an array in a class body';
    is %of-type<C2>, '$[1, 2]', '... in a class header';
    is %of-type<C3>, '${:a(1)}', 'a hash in a class body';
    is %of-type<C4>, '${:a(1)}', '... in a class header';
    is %of-type<C5>, 'Bool::True', 'no argument in a class body';
    is %of-type<C6>, '3', 'a parenthesized argument in a class body';
}

{
    role R1 { also is rec[1, 2] }
    role R2 is rec[1, 2] { }
    role R3 { also is rec{a => 1} }
    role R4 is rec{a => 1} { }
    is %of-type<R1>, '$[1, 2]', 'an array in a role body';
    is %of-type<R2>, '$[1, 2]', '... in a role header';
    is %of-type<R3>, '${:a(1)}', 'a hash in a role body';
    is %of-type<R4>, '${:a(1)}', '... in a role header';
}

{
    grammar G1 { also is rec[1, 2] }
    grammar G2 is rec[1, 2] { }
    grammar G3 { also is rec }
    grammar G4 is rec{a => 1} { }
    is %of-type<G1>, '$[1, 2]', 'an array in a grammar body';
    is %of-type<G2>, '$[1, 2]', '... in a grammar header';
    is %of-type<G3>, 'Bool::True', 'no argument in a grammar body';
    is %of-type<G4>, '${:a(1)}', 'a hash in a grammar header';
    ok $_ ~~ Grammar, "{.^name} is still a grammar" for G1, G2, G3, G4;
}

{
    my $k1 = class K1 is rec[1, 2] { };
    my $k2 = class K2 { also is rec{a => 1} };
    is %of-type<K1>, '$[1, 2]', 'an array in the header of a class expression';
    is %of-type<K2>, '${:a(1)}', 'a hash in the body of a class expression';
    my $anon = class :: is rec[1, 2] { };
    nok $anon.new.defined.not, 'an anonymous class with an array argument';
}

{
    class H { also is hidden; method m { 1 } }
    class D is H { method m { nextsame } }
    is H.m, 1, 'also is hidden in a class';
    nok D.new.m.defined, '... whose methods nextsame passes over';
}
