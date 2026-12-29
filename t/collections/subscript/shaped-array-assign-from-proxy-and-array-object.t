use Test;
use MONKEY-SEE-NO-EVAL;

# A shaped array takes the elements of a Proxy value and of array objects.
# Each program is run by EVAL; its output, or the first line of its error, is compared.

plan 18;

sub shows(Str $code, Str $expected) {
    my $got = '';
    {
        my $*OUT = class {
            method print(*@a) { $got ~= @a.join; True }
            method say(*@a) { $got ~= @a.map(*.gist).join ~ "\n"; True }
            method flush { True }
        }
        try EVAL $code;
        $got ~= 'ERR ' ~ $!.message.lines[0] if $!;
    }
    is $got, $expected, $code.trim;
}

shows Q:to/CODE/, "[1 2 3 4]\n";
    sub b is rw { Proxy.new(FETCH => -> $ { [1,2,3,4] }, STORE => -> $, $ {}) }; my @t[4] = b(); say @t
    CODE

shows Q:to/CODE/, "[1 2 3 4]\n";
    sub b is rw { Proxy.new(FETCH => -> $ { my $x = [1,2,3,4]; $x }, STORE => -> $, $ {}) }; my @t[4] = b(); say @t
    CODE

shows Q:to/CODE/, "[1 2 3 4]\n";
    sub b($n) is rw { Proxy.new(FETCH => -> $ { $n ?? b($n-1) !! [1,2,3,4] }, STORE => -> $, $ {}) }; my @t[4] = b(1); say @t
    CODE

shows Q:to/CODE/, "[1 2 3 4]\n[[1, 2, 3, 4],]\n";
    my class C { has $.a = [1,2,3,4]; method b is rw { Proxy.new(FETCH => -> $ { $.a }, STORE => -> $, $ {}) } }; my @t[4] = C.new.b; say @t; my @z = C.new.b; say @z.raku
    CODE

shows Q:to/CODE/, "[1 2 3 4]\n[[1, 2, 3, 4],]\n";
    my class C { has @.a = [1,2,3,4]; method b is rw { Proxy.new(FETCH => -> $ { $.a }, STORE => -> $, $ {}) } }; my @t[4] = C.new.b; say @t; my @z = C.new.b; say @z.raku
    CODE

shows Q:to/CODE/, "22\n";
    my class W { has Str $.indent is rw = ''; method w { temp $!indent ~= '  '; $!indent.chars } }; my $w = W.new; (1..2).map({ my \op = 'x'; my \pad = op eq 'E' ?? '' !! $w.indent; pad ~ $w.w }).join.say
    CODE

shows Q:to/CODE/, "[0 0 6 7]\n[0 0 6 7]\n[0 0 6 7]\n";
    my class C { method o($n) is rw { my &F := do given $n { when 'm' { -> $ { [0,0,6,7] } }; when 'c' { -> $ { Any // self.o('m') } }; default { -> $ { Any // self.o('c') } } }; Proxy.new: FETCH => &F, STORE => -> $, $ { } } }; my @t[4] = C.o('t'); say @t; my @u[4] = C.o('m'); say @u; my @v[4] = C.o('c'); say @v
    CODE

shows Q:to/CODE/, "[1 2 3 4]\n";
    sub b($n) is rw { Proxy.new(FETCH => -> $ { my $x = $n ?? b($n-1) !! [1,2,3,4]; $x // 1 }, STORE => -> $, $ {}) }; my @t[4] = b(3); say @t
    CODE

shows Q:to/CODE/, "[1 2 3 4]\n";
    my class A is Array { }; my $a = A.new(1,2,3,4); my @t[4] = $a; say @t
    CODE

shows Q:to/CODE/, "[1 2 3 4]\n[[1 2]\n [3 4]]\n";
    my class A is Array { }; my @a := A.new(1,2,3,4); my @t[4] = @a; say @t; my @u[2;2] = A.new((1,2),(3,4)); say @u
    CODE

shows Q:to/CODE/, "[1 2]\n";
    my class A is List { }; my @t[2] = A.new(1,2); say @t
    CODE

shows Q:to/CODE/, "[1 2]\n[1 2]\n";
    my class A does Iterable { method iterator { (1,2).iterator } }; my @t[2] = A.new; say @t; @t = A.new; say @t
    CODE

shows Q:to/CODE/, "[1 2]\n[3 4]\n";
    my role R { }; my @t[2] = [1,2] but R; say @t; @t = [3,4] but R; say @t
    CODE

shows Q:to/CODE/, "[1 2 3 4]\n";
    my class A is Array { }; my int @t[4] = A.new(1,2,3,4); say @t
    CODE

shows Q:to/CODE/, "ERR Index 4 for dimension 1 out of range (must be 0..3)";
    my class A is Array { }; my @t[4] = A.new(1,2,3,4,5); say @t
    CODE

shows Q:to/CODE/, "[1 2 3 4]\n1\n[1 2 3 4]\n[1 2 3 4]\n[1 2 3 4]\n";
    my class L is Array {}; my $x = L.new(1,2,3,4); my @a[4] = $x; say @a; my @b = $x; say @b.elems; sub f { $x }; my @c[4] = f(); say @c; my @d[4]; @d = f(); say @d; @d = $x; say @d
    CODE

shows Q:to/CODE/, "[1 2 3]\n[1 2 3]\n[1 2 3]\n[1 2 3]\n";
    my class It does Iterable { method iterator { (1,2,3).iterator } }; my $x = It.new; my @a[3] = $x; say @a; sub f { $x }; my @c[3] = f(); say @c; my @d[3]; @d = f(); say @d; @d = It.new; say @d
    CODE

shows Q:to/CODE/, "[1 2 3 4]\n1\n4\n1\n";
    my class L is Array {}; my $x = L.new(1,2,3,4); sub p is rw { Proxy.new(FETCH => -> $ { $x }, STORE => -> $, $v { }) }; my @a[4] = p(); say @a; my @b = p(); say @b.elems; my $k = p(); say $k.elems; my ($q, $r) = p(); say $q
    CODE
