use Test;

# An operator works on the value of the variable whose container a closure
# hands back (#24116).

plan 27;

# The value of `c`, or the name of the exception it throws.
sub e(&c) { my $r = try c(); $! ?? $!.^name !! $r }

is (e({ my @o; my $x = (1,2,3); my &f = { $x }; @o.push(~((f() (|) 1).elems, (f() (&) 1), (f() (-) 1).elems, (1 (^) f()).elems, (f() (+) f()).elems, (f() (.) 1)).gist); @o.join("|") })).raku,
    Q｢"(3 Set(1) 2 2 3 Bag(1))"｣;
is (e({ my @o; my $x = set(1,2); my &f = { $x }; @o.push(~((f() (|) 1).elems, (f() (<=) (1,2,3)), (1 (elem) f()), (f() (cont) 2), (f() (==) set(1,2)), abs(f())).gist); @o.join("|") })).raku,
    Q｢"(2 True True True True 2)"｣;
is (e({ my @o; my $x = (1..4); my &f = { $x }; @o.push(~((f() (|) 1).elems).gist); @o.push(~(1 (elem) f()).gist); @o.push(~(f() ~~ f()).gist); @o.push(~(3 ~~ f()).gist); @o.push(~([+] f()).gist); @o.push(~(f() == 4).gist); @o.join("|") })).raku,
    Q｢"4|True|True|True|4|True"｣;
is (e({ my @o; my $x = {a=>1}; my &f = { $x }; @o.push(~((f() (|) 1).elems).gist); @o.push(~(f() ~~ f()).gist); @o.push(~("a" (elem) f()).gist); @o.push(~(f() eqv f()).gist); @o.push(~(+f()).gist); @o.push(~(-f()).gist); @o.join("|") })).raku,
    Q｢"2|True|True|True|1|-1"｣;
is (e({ my @o; my $x = (a=>1); my &f = { $x }; @o.push(~(f() ~~ f()).gist); @o.push(~(abs(f())).gist); @o.join("|") })).raku,
    Q｢"X::Multi::NoMatch"｣;
is (e({ my @o; my $x = (1,2,3); my &f = { $x }; @o.push(~(f() cmp 2, (f() before 3), (f() after 3), (f() cmp f()), (f() leg "b"), (f() <=> 3), (2 cmp f())).gist); @o.join("|") })).raku,
    Q｢"(Less True False Same Less Same More)"｣;
is (e({ my @o; my $x = bag(1,1,2); my &f = { $x }; @o.push(~(f() == 3, f() + 1, f() < 4, f() >= 3, (f() min 9), (f() max 1)).gist); @o.join("|") })).raku,
    Q｢"(True 4 True True Bag(1(2) 2) Bag(1(2) 2))"｣;
is (e({ my @o; my $x = 1+2i; my &f = { $x }; @o.push(~(+^f()).gist); @o.join("|") })).raku,
    Q｢"X::Numeric::Real"｣;
is (e({ my @o; my $x = 1+2i; my &f = { $x }; @o.push(~(f() +& 1).gist); @o.join("|") })).raku,
    Q｢"X::Numeric::Real"｣;
is (e({ my @o; my $x = Buf.new(1,2); my &f = { $x }; @o.push(~(f() eq "3").gist); @o.join("|") })).raku,
    Q｢"X::Buf::AsStr"｣;
is (e({ my @o; my $x = Buf.new(1,2); my &f = { $x }; @o.push(~(f() leg "b").gist); @o.join("|") })).raku,
    Q｢"X::Buf::AsStr"｣;
is (e({ my @o; my $x = Buf.new(1,2); my &f = { $x }; @o.push(~(f() x 2).gist); @o.join("|") })).raku,
    Q｢"X::Buf::AsStr"｣;
is (e({ my @o; my $x = Buf.new(1,2); my &f = { $x }; @o.push(~(f() %% 2).gist); @o.join("|") })).raku,
    Q｢"X::Multi::NoMatch"｣;
is (e({ my @o; my $x = Duration.new(3); my &f = { $x }; @o.push(~(abs(f())).gist); @o.push(~(abs(-f())).gist); @o.push(~(f() cmp f()).gist); @o.push(~(f() == 3).gist); @o.push(~(f() < 4).gist); @o.join("|") })).raku,
    Q｢"3|3|Same|True|True"｣;
is (e({ my @o; my $x = (3,1,2); my &f = { $x }; @o.push(~([+] f()).gist); @o.push(~([max] f()).gist); @o.push(~(f().sort).gist); @o.push(~([~] f(), 4).gist); @o.push(~([*] |f()).gist); @o.push(~([<] f()).gist); @o.join("|") })).raku,
    Q｢"3|(3 1 2)|(1 2 3)|3 1 24|6|True"｣;
is (e({ my @o; my $x = "ab"; my &f = { $x }; @o.push(~(f() ~ 1, f() x 2, (f() xx 2), f() eq "ab", (f() ~~ /a/), (f() ~~ Str), (f() ~~ "ab"), !f(), ?f(), ~f(), so f(), not f()).gist); @o.join("|") })).raku,
    Q｢"(ab1 abab (ab ab) True ｢a｣ True True False True ab True False)"｣;
is (e({ my @o; my $x = 5; my &f = { $x }; @o.push(~(f() +< 1, f() +> 1, f() +| 2, f() +^ 1, +^f(), f() ** 2, f() div 2, f() mod 3, f() gcd 10, f() lcm 2, ^f(), f()..7, f()...7, (f() ?| 0), (f() ?& 1), f() <=> 2).gist); @o.join("|") })).raku,
    Q｢"(10 2 7 True True More)"｣;
is (e({ my @o; my $x = (1,2); my &f = { $x }; @o.push(~((f() X f()), (f() Z f()), (f() X+ 1), (f() >>+>> 1), (f() «+» f()), f().elems, (0, f()).flat).gist); @o.join("|") })).raku,
    Q｢"((((1 2) (1 2))) (((1 2) (1 2))) (3) (2 3) (2 4) 2 (0 (1 2)))"｣;
is (e({ my @o; my $x = Any; my &f = { $x }; @o.push(~(f() // 3).gist); @o.push(~(f() || 4).gist); @o.push(~((f() andthen 1)).gist); @o.push(~(f() ~~ Any).gist); @o.push(~(f() === Any).gist); @o.push(~(f().defined).gist); @o.push(~((f() orelse 7)).gist); @o.join("|") })).raku,
    Q｢"3|4|()|True|True|False|7"｣;
is (e({ my @o; class A20 { has $.v is rw = (1,2,3) }; my $a = A20.new; @o.push(~(($a.v (|) 1).elems, ($a.v cmp 2), (2 (elem) $a.v), ($a.v ~~ $a.v), [+] $a.v).gist); @o.join("|") })).raku,
    Q｢"(3 Less True True 3)"｣;
is (e({ my @o; my $x = (1..4); my sub f is rw { $x }; @o.push(~((f() (|) 1).elems).gist); @o.push(~(1 (elem) f()).gist); @o.push(~(f() ~~ f()).gist); @o.push(~([+] f()).gist); @o.push(~(f() == 4).gist); @o.push(~(f() cmp 2).gist); @o.push(~(f() eqv 1..4).gist); @o.push(~(f() === $x).gist); @o.join("|") })).raku,
    Q｢"4|True|True|4|True|Less|True|True"｣;
is (e({ my @o; my $x = Date.new("2025-01-02"); my &f = { $x }; @o.push(~(f() + 1).gist); @o.push(~(f() - f()).gist); @o.push(~(f() cmp f()).gist); @o.push(~(f() < f()).gist); @o.push(~(f() == f()).gist); @o.push(~(f() eq "2025-01-02").gist); @o.push(~(f().succ).gist); @o.push(~(f() ~~ Date).gist); @o.join("|") })).raku,
    Q｢"2025-01-03|0|Same|False|True|True|2025-01-03|True"｣;
is (e({ my @o; my $x = v1.2; my &f = { $x }; @o.push(~(f() cmp v1.3).gist); @o.push(~(f() ~~ v1.2+).gist); @o.push(~(f() before v2).gist); @o.push(~(f() eqv v1.2).gist); @o.push(~((f() max v1.1)).gist); @o.join("|") })).raku,
    Q｢"Less|True|True|True|v1.2"｣;
is (e({ my @o; my $x = {a=>1}; my &f = { $x }; @o.push(~(f() cmp f()).gist); @o.push(~(f() eq "a\t1").gist); @o.push(~((f() (+) {a=>2})<a>).gist); @o.push(~(f() == 1).gist); @o.push(~(?f()).gist); @o.join("|") })).raku,
    Q｢"Same|True|3|True|True"｣;
is (e({ my @o; my $x = mix(<a a b>); my &f = { $x }; @o.push(~((f() (+) f()).total).gist); @o.push(~((f() (.) f())<a>).gist); @o.push(~(f() (<) f()).gist); @o.push(~(f() ~~ f()).gist); @o.push(~(f() (>=) f()).gist); @o.join("|") })).raku,
    Q｢"6|4|False|True|True"｣;
is (e({ my @o; my $x = 7; my &f = { $x }; @o.push(~(f().sqrt.Int, sqrt(f()).Int, floor(f()), chr(f()+60), f().Str, "{f()}", max(f(), 3), min(f(), 3), sum(f(), 1), sign(f()), round(f()), exp(f()).Int).gist); @o.join("|") })).raku,
    Q｢"(2 2 7 C 7 7 7 3 8 1 7 1096)"｣;
is (e({ my @o; my $x = [3,4]; my &f = { $x }; @o.push(~((f() (|) 3).elems, (3 (elem) f()), f() == 2, f() eqv [3,4], (f() cmp [3,5]), [+] f()).gist); @o.push(~(f() ~~ [3,4]).gist); @o.push(~(f() ~~ (3,4)).gist); @o.join("|") })).raku,
    Q｢"(2 True True True Less 2)|True|True"｣;
