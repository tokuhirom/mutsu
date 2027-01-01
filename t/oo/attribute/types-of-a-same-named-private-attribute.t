use Test;

plan 36;

# A parent and a child both declare `$!v`, with different types. The type that
# a write is checked against is that of the class the code is written in, on
# every call: a closure's `$!v` as its last value asks for the container, which
# used to keep the child's type from then on.

sub runs($what, &code, *@want) {
    for @want.kv -> $i, $want {
        is ((try code()) // $!.^name), $want, "$what, call {$i + 1}";
    }
}

{
    class P { has $!v = "a"; method pk { -> { $!v ~= "z"; $!v } }; method pv { $!v } }
    class C is P { has Int $!v = 1; method ck { -> { $!v += 2; $!v } }; method cv { $!v } }
    my $o = C.new;
    runs "untyped in the parent", { $o.pk()() }, 'az', 'azz', 'azzz';
    runs "Int in the child", { $o.ck()() }, 3, 5;
    is "{$o.pv} {$o.cv}", 'azzz 5', 'each class has its own';
}
{
    class P2 { has Int $!v = 1; method pk { -> { $!v++; $!v } }; method bad { -> { $!v = "x"; $!v } } }
    class C2 is P2 { has $!v = "a"; method ck { -> { $!v ~= "z"; $!v } } }
    my $o = C2.new;
    runs "untyped in the child", { $o.ck()() }, 'az', 'azz', 'azzz';
    runs "Int in the parent", { $o.pk()() }, 2, 3;
    runs "the parent's type still holds", { $o.bad()() },
        'X::TypeCheck::Assignment', 'X::TypeCheck::Assignment';
}
{
    class P3 { has Int $!v = 1; method run(&f) { f() } }
    class C3 is P3 { has $!v = "a"; method ck { -> { $!v = "z" ~ $!v; $!v } } }
    my $o = C3.new;
    runs "called by a method of the parent", { $o.run($o.ck) }, 'za', 'zza';
}
{
    class P4 { has $!v is default("none") = "a"; method pk { -> { $!v = Nil; $!v } } }
    class C4 is P4 { has Int $!v is default(7) = 1; method ck { -> { $!v = Nil; $!v } } }
    my $o = C4.new;
    runs "the parent's default", { $o.pk()() }, 'none', 'none';
    runs "the child's default", { $o.ck()() }, 7, 7;
}
{
    role R { has Int $!v = 1; method rk { -> { $!v++; $!v } }; method raw-r is rw { $!v } }
    class D does R { }
    class E is D { has $!v = "a"; method ek { -> { $!v ~= "z"; $!v } }; method go { self.rk()() } }
    my $o = E.new;
    runs "untyped beside a role's", { $o.ek()() }, 'az', 'azz';
    runs "the role's own", { $o.rk()() }, 2, 3;
    runs "the role's, from a method of the child", { $o.go }, 4, 5;
    runs "the role's type holds", { $o.raw-r = "x" }, 'X::TypeCheck::Assignment';
}
{
    role M { has Int $!v = 1; method mk { -> { $!v++; $!v } } }
    class F { has $!v = "a"; method fk { -> { $!v ~= "z"; $!v } } }
    my $o = F.new but M;
    runs "under a mixed-in role's Int", { $o.fk()() }, 'az', 'azz';
    runs "the mixed-in role's", { $o.mk()() }, 2, 3;
}
{
    class P5 { has $!v where { $_ < 5 } = 1; method pk { -> { $!v += 2; $!v } } }
    class C5 is P5 { has $!v = 1; method ck { -> { $!v += 9; $!v } } }
    my $o = C5.new;
    runs "no where clause in the child", { $o.ck()() }, 10, 19;
    runs "a where clause in the parent", { $o.pk()() }, 3, 'X::TypeCheck::Assignment';
}
{
    class P6 { has $!v is default("none") = "a"; method pv { $!v } }
    class C6 is P6 { has $!v = 1; method ck { -> { $!v = Nil; $!v } } }
    my $o = C6.new;
    runs "no default in the child", { $o.ck()().^name }, 'Any', 'Any';
}
