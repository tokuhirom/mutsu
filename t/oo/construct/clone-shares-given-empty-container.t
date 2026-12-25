use Test;

# A clone shares an `@` or `%` attribute that was given to the constructor or
# assigned to, an empty one included; one that nothing has touched is each
# object's own (#24045). Each row is a program and what it prints.

my @rows =
    ｢class A { has @.a }; my @e; my $x = A.new(a => @e); my $y = $x.clone; $y.a.push(1); say $x.a, $y.a｣
        => ｢[1][1]
｣,
    ｢class A { has @.a }; my $x = A.new(a => [1]); my $y = $x.clone; $y.a.push(1); say $x.a, $y.a｣
        => ｢[1 1][1 1]
｣,
    ｢class A { has @.a }; my $x = A.new; my $y = $x.clone; $y.a.push(1); say $x.a, $y.a｣
        => ｢[][1]
｣,
    ｢class A { has @.a = 1, 2 }; my $x = A.new; my $y = $x.clone; $y.a.push(1); say $x.a, $y.a｣
        => ｢[1 2 1][1 2 1]
｣,
    ｢class A { has @.a = [] }; my $x = A.new; my $y = $x.clone; $y.a.push(1); say $x.a, $y.a｣
        => ｢[1][1]
｣,
    ｢class A { has @.a = () }; my $x = A.new; my $y = $x.clone; $y.a.push(1); say $x.a, $y.a｣
        => ｢[1][1]
｣,
    ｢class A { has %.a }; my $x = A.new(a => {}); my $y = $x.clone; $y.a<k> = 1; say $x.a, $y.a｣
        => ｢{k => 1}{k => 1}
｣,
    ｢class A { has %.a }; my $x = A.new; my $y = $x.clone; $y.a<k> = 1; say $x.a, $y.a｣
        => ｢{}{k => 1}
｣,
    ｢class A { has @.a }; my $x = A.new; $x.a.push(5); my $y = $x.clone; $y.a.push(1); say $x.a, $y.a｣
        => ｢[5 1][5 1]
｣,
    ｢class A { has @.a }; my $x = A.new; $x.a = (); my $y = $x.clone; $y.a.push(1); say $x.a, $y.a｣
        => ｢[1][1]
｣,
    ｢class A { has @.a; submethod BUILD { } }; my $x = A.new; my $y = $x.clone; $y.a.push(1); say $x.a, $y.a｣
        => ｢[][1]
｣,
    ｢class A { has @.a; submethod BUILD { @!a = () } }; my $x = A.new; my $y = $x.clone; $y.a.push(1); say $x.a, $y.a｣
        => ｢[1][1]
｣,
    ｢class A { has Int @.a }; my $x = A.new; my $y = $x.clone; $y.a.push(1); say $x.a, $y.a｣
        => ｢[][1]
｣,
    ｢class A { has @.a[3] }; my $x = A.new; my $y = $x.clone; $y.a[0] = 1; say $x.a, $y.a｣
        => ｢[1 (Any) (Any)][1 (Any) (Any)]
｣,
    ｢class A { has Int @.a[3] }; my $x = A.new; my $y = $x.clone; $y.a[0] = 1; say $x.a, $y.a｣
        => ｢[1 (Int) (Int)][1 (Int) (Int)]
｣,
    ｢class A { has int @.a }; my $x = A.new; my $y = $x.clone; $y.a.push(1); say $x.a, $y.a｣
        => ｢[][1]
｣,
    ｢class A { has %.a is SetHash }; my $x = A.new; my $y = $x.clone; $y.a<k> = True; say $x.a, $y.a｣
        => ｢SetHash(k)SetHash(k)
｣,
    ｢class A { has @.a is built(:bind) }; my @e; my $x = A.new(a => @e); my $y = $x.clone; $y.a.push(1); say $x.a, $y.a｣
        => ｢[1][1]
｣,
    ｢class A { has @.a }; my $x = A.new; my $y = $x.clone(a => (7,)); $y.a.push(1); say $x.a, $y.a｣
        => ｢[][7 1]
｣,
    ｢class A { has @.a }; class B is A { }; my @e; my $x = B.new(a => @e); my $y = $x.clone; $y.a.push(1); say $x.a, $y.a｣
        => ｢[1][1]
｣,
    ｢class A { has Int @.a }; my @e; my $x = A.new(a => @e); my $y = $x.clone; $y.a.push(1); say $x.a, $y.a｣
        => ｢[1][1]
｣,
    ｢class A { has Int %.a }; my $x = A.new(a => {}); my $y = $x.clone; $y.a<k> = 1; say $x.a, $y.a｣
        => ｢{k => 1}{k => 1}
｣,
    ｢class A { has Int @.a; has $.b }; my @e; my $x = A.new(b => 1); my $y = $x.clone; $y.a.push(1); say $x.a, $y.a｣
        => ｢[][1]
｣,
    ｢class A { has @.a; method c { @!a = () } }; my $x = A.new; $x.c; my $y = $x.clone; $y.a.push(1); say $x.a, $y.a｣
        => ｢[1][1]
｣,
    ｢class A { has @.a; method c { @!a.push(1) } }; my $x = A.new; my $y = $x.clone; $y.c; say $x.a, $y.a｣
        => ｢[][1]
｣,
    ｢class A { has @.a; has $.b }; my @e; my $x = A.new(a => @e); my $y = $x.clone(b => 2); $y.a.push(1); say $x.a, $y.a｣
        => ｢[1][1]
｣,
    ｢class A { has @.a; has $.b }; my $x = A.new; my $y = $x.clone(b => 2); $y.a.push(1); say $x.a, $y.a｣
        => ｢[][1]
｣,
    ｢class A { has @.a; has $.b }; my @e; my $x = A.new(a => @e); my $y = $x.clone(b => 2); $y.a = 3, 4; say $x.a, $y.a｣
        => ｢[][3 4]
｣,
    ｢my class P { has @.a }; my @e; for ^3 { my $x = P.new(a => @e); my $y = $x.clone; $y.a.push(1); say $x.a, $y.a, @e }｣
        => ｢[1][1][]
[1][1][]
[1][1][]
｣,
    ｢class A { has @.a }; my $x = A.bless(a => []); my $y = $x.clone; $y.a.push(1); say $x.a, $y.a｣
        => ｢[1][1]
｣,
    ｢class A { has @.a; method new(@a) { self.bless(:@a) } }; my $x = A.new([]); my $y = $x.clone; $y.a.push(1); say $x.a, $y.a｣
        => ｢[1][1]
｣,
    ｢class A { has @.a }; say A.new(a => []) eqv A.new, A.new(a => []).raku｣
        => ｢TrueA.new(a => [])
｣,
    ｢my @a; @a = (); say @a.WHICH eq @a.WHICH; my @b := @a; say @b =:= @a, @a eqv []｣
        => ｢True
TrueTrue
｣,
;

plan +@rows;

for @rows {
    my $proc = run $*EXECUTABLE, '-e', .key, :out, :err;
    my $err = $proc.err.slurp(:close);
    is $proc.out.slurp(:close) ~ $err, .value, .key;
}
