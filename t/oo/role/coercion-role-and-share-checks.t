use Test;

# Coercions of an itemized list, type objects of a class with a role, and the type check of `$x = @a`.
# Each row is a program and everything it prints, the errors included.

my @rows =
    ｢role Box[::T] {}; class IB does Box[Int] {}; say IB ~~ Box[Str]; say IB ~~ Box[Int]; say IB ~~ Box; say IB.does(Box[Str]); say IB.does(Box[Int]); say IB.does(Box)｣
        => ｢False
True
True
False
True
True
｣,
    ｢role Box[::T] {}; class IB does Box[Int] {}; my IB $x; say $x ~~ Box[Str]; say IB.new ~~ Box[Str]; say IB.new.does(Box[Str]); say IB ~~ Box[Cool]; say IB.new ~~ Box[Cool]｣
        => ｢False
False
False
True
True
｣,
    ｢role Box[::T] {}; role Two[::T] does Box[T] {}; class IB does Two[Int] {}; say IB ~~ Box[Str]; say IB ~~ Box[Int]; say IB.new ~~ Box[Str]; say IB.new ~~ Box[Int]｣
        => ｢False
True
False
True
｣,
    ｢role Box[::T] {}; class IB does Box[Int] does Box[Str] {}; say IB ~~ Box[Str]; say IB ~~ Box[Int]; say IB ~~ Box[Num]｣
        => ｢True
True
False
｣,
    ｢role Box[$n] {}; class IB does Box[3] {}; say IB ~~ Box[3]; say IB ~~ Box[4]; say IB.^does(Box[4]); say IB.^does(Box[3])｣
        => ｢True
False
False
True
｣,
    ｢sub f(Array(Any) $z) { say $z.raku }; my $x = (1,2); f($x); f($(1,2)); f((1,2)); f([1,2]); f(1); f($[1,2])｣
        => ｢$[1, 2]
$[1, 2]
$[1, 2]
$[1, 2]
$[1]
$[1, 2]
｣,
    ｢my $x = (1,2); my Array(Any) $z = $x; say $z.raku; my Array() $y = $x; say $y.raku; my List() $l = $[1,2]; say $l.raku｣
        => ｢$[1, 2]
$[1, 2]
$[1, 2]
｣,
    ｢sub f(Array(Any) $z) { say $z.raku }; f({a => 1}); f(${a => 1}); f("a"); f(1..3); f((1,2).Seq); my %h = b => 1; f(%h); my $s = set(1); f($s)｣
        => ｢$[:a(1)]
$[:a(1)]
$["a"]
$[1, 2, 3]
$[1, 2]
$[:b(1)]
$[1 => Bool::True]
｣,
    ｢sub f(Array() $z) { say $z.raku }; my $x = (1,(2,3)); f($x); my $q = 1..3; f($q); my $h = {a => 1}; f($h)｣
        => ｢$[1, (2, 3)]
$[1, 2, 3]
$[:a(1)]
｣,
    ｢sub f(--> Array(Any)) { my $x = (1,2); $x }; say f().raku; sub g(Hash() $h) { say $h.raku }; my $p = (a => 1, b => 2); g($p)｣
        => ｢[1, 2]
${:a(1), :b(2)}
｣,
    ｢sub f(Set() $z) { say $z.raku }; my $x = (1,2); f($x); sub g(Seq() $z) { say $z.raku }; g($x); sub h(Slip() $z) { say $z.raku }; h($x)｣
        => ｢Set.new(1,2)
$((1, 2).Seq)
$(slip(1, 2))
｣,
    ｢sub law(&c) { say c(0); say c([1]) }; law -> $value { my Int $i; try { $i = $value; 1 } }｣
        => ｢1
Nil
｣,
    ｢sub law(&c) { say c(0); say c([1]) }; law -> $value { my Int $i; my $l; [?(try { $i = $value; 1 }), ?(try { $l = $value; 1})] }｣
        => ｢[True True]
[False True]
｣,
    ｢sub law(&c) { say c(0); say c([1]) }; law -> $value { my Int $i; my List $l; [?(try { $i = $value; 1 }), ?(try { $l = $value; 1})] }｣
        => ｢[True False]
[False True]
｣,
    ｢sub law(&c) { say c(0); say c([1]) }; law -> $value { my Int $i; my Str $l; [?(try { $i = $value; 1 }), ?(try { $l = $value; 1})] }｣
        => ｢[True False]
[False False]
｣,
    ｢sub law(&c) { say c([1]); say c([1]) }; law -> $value { my Int $i; my List $l; [?(try { $i = $value; 1 }), ?(try { $l = $value; 1})] }｣
        => ｢[False True]
[False True]
｣,
    ｢sub law(&c) { say c(0); say c("a") }; law -> $value { my Int $i; my Str $l; [?(try { $i = $value; 1 }), ?(try { $l = $value; 1})] }｣
        => ｢[True False]
[False True]
｣,
    ｢sub law($v, &c) { for ^3 { c($v) } }; law [1], -> $value { my Int $i; my List $l; say [?(try { $i = $value; 1 }), ?(try { $l = $value; 1})] }｣
        => ｢[False True]
[False True]
[False True]
｣,
    ｢for 0, [1] -> $value { my Int $i; my List $l; say [?(try { $i = $value; 1 }), ?(try { $l = $value; 1})] }｣
        => ｢[True False]
[False True]
｣,
    ｢sub f($value) { my Int $i; my List $l; say [?(try { $i = $value; 1 }), ?(try { $l = $value; 1})] }; f(0); f([1])｣
        => ｢[True False]
[False True]
｣,
    ｢sub f($value) { my Int $i; try { $i = $value }; say $i }; f(0); f([1])｣
        => ｢0
(Int)
｣,
    ｢say ("k-5" => 1).raku; say ("k-a" => 1).raku; say ("a'b" => 1).raku; say ("k5" => 1).raku; say ("a-" => 1).raku; say ("a--b" => 1).raku; say ("a'5" => 1).raku; say {"k-5" => 1}.raku; say \("k-5" => 1).raku; say \(|("k-5" => 1)).raku; say ("é-b" => 1).raku; say Map.new("k-5", 1).raku｣
        => ｢"k-5" => 1
:k-a(1)
:a'b(1)
:k5(1)
"a-" => 1
"a--b" => 1
"a'5" => 1
{"k-5" => 1}
\("k-5" => 1)
\("k-5" => 1)
:é-b(1)
Map.new(("k-5" => 1))
｣,
    ｢say ("k-5" => True).raku; say ("k-5" => False).raku; say ("k-5" => "x").raku; say Pair.new("k-5", 1).raku; my %h = "k-5" => 1; say %h.raku; my Int %i = "k-5" => 1; say %i.raku｣
        => ｢"k-5" => Bool::True
"k-5" => Bool::False
"k-5" => "x"
"k-5" => 1
{"k-5" => 1}
(my Int % = "k-5" => 1)
｣,
    ｢sub f($value) { my Int $i; $i = $value; say $i }; f([1])｣
        => ｢Type check failed in assignment to $i; expected Int but got Array ([1])
  in sub f at -e line 1
  in block <unit> at -e line 1

｣,
    ｢sub f($value) { my Int $i; $i = $value; say $i }; f({a=>1})｣
        => ｢Type check failed in assignment to $i; expected Int but got Hash ({:a(1)})
  in sub f at -e line 1
  in block <unit> at -e line 1

｣,
    ｢sub f($value) { my Int $i; $i = $value; say $i }; f((1,2))｣
        => ｢Type check failed in assignment to $i; expected Int but got List ((1, 2))
  in sub f at -e line 1
  in block <unit> at -e line 1

｣,
    ｢sub f($value) { my Int $i = $value; say $i }; f([1])｣
        => ｢Type check failed in assignment to $i; expected Int but got Array ([1])
  in sub f at -e line 1
  in block <unit> at -e line 1

｣,
    ｢my $value = [1]; my Int $i; $i = $value; say $i｣
        => ｢Type check failed in assignment to $i; expected Int but got Array ([1])
  in block <unit> at -e line 1

｣,
    ｢sub f($value) { my Str $i; $i = $value; say $i }; f([1])｣
        => ｢Type check failed in assignment to $i; expected Str but got Array ([1])
  in sub f at -e line 1
  in block <unit> at -e line 1

｣,
    ｢sub f($value) { my Int:D $i = 1; $i = $value; say $i }; f([1])｣
        => ｢Type check failed in assignment to $i; expected Int:D but got Array ([1])
  in sub f at -e line 1
  in block <unit> at -e line 1

｣,
    ｢class A { has Int $.x is rw }; sub f($value) { my $a = A.new; $a.x = $value; say $a.x }; f([1])｣
        => ｢Type check failed in assignment to $!x; expected Int but got Array ([1])
  in sub f at -e line 1
  in block <unit> at -e line 1

｣,
    ｢sub f($value) { my Int @i; @i[0] = $value; say @i }; f([1])｣
        => ｢Type check failed for an element of @i; expected Int but got Array ([1])
  in sub f at -e line 1
  in block <unit> at -e line 1

｣,
    ｢my @a = 1; my Int $i; $i = @a; say $i｣
        => ｢Type check failed in assignment to $i; expected Int but got Array ([1])
  in block <unit> at -e line 1

｣,
    ｢my %a = a=>1; my Int $i; $i = %a; say $i｣
        => ｢Type check failed in assignment to $i; expected Int but got Hash ({:a(1)})
  in block <unit> at -e line 1

｣,
    ｢my @a = 1; my List $i; $i = @a; say $i; @a.push(2); say $i｣
        => ｢[1]
[1 2]
｣,
    ｢my @a = 1; my Array $i; $i = @a; say $i; @a.push(2); say $i｣
        => ｢[1]
[1 2]
｣,
    ｢my @a = 1; my Positional $i; $i = @a; say $i｣
        => ｢[1]
｣,
    ｢my @a = 1; my Array() $i; $i = @a; say $i.raku｣
        => ｢$[1]
｣,
    ｢my @a = 1; my Str() $i; $i = @a; say $i.raku｣
        => ｢"1"
｣,
    ｢my @a = 1; subset S of Array where *.elems > 1; my S $i; $i = @a; say $i.raku｣
        => ｢Type check failed in assignment to $i; expected S but got Array ([1]). You have to pass an explicitly typed
array, not one that just might happen to contain elements of the correct
type.
  in block <unit> at -e line 1

｣,
    ｢my @a = 1; subset S of Int; my S $i; $i = @a; say $i.raku｣
        => ｢Type check failed in assignment to $i; expected S but got Array ([1])
  in block <unit> at -e line 1

｣,
    ｢my @a = 1; my int $i; $i = @a; say $i.raku｣
        => ｢This type cannot unbox to a native integer: P6opaque, Array
  in block <unit> at -e line 1

｣,
    ｢my @a = 1; my Int $i; { $i = @a }; say $i｣
        => ｢Type check failed in assignment to $i; expected Int but got Array ([1])
  in block <unit> at -e line 1

｣,
    ｢my @a = 1; my Int $i; my $r = ($i = @a); say $i｣
        => ｢Type check failed in assignment to $i; expected Int but got Array ([1])
  in block <unit> at -e line 1

｣,
    ｢my @a = 1; our Int $i; $i = @a; say $i｣
        => ｢Type check failed in assignment to $i; expected Int but got Array ([1])
  in block <unit> at -e line 1

｣,
    ｢my @a = 1; state Int $i; $i = @a; say $i｣
        => ｢Type check failed in assignment to $i; expected Int but got Array ([1])
  in block <unit> at -e line 1

｣,
    ｢my @a = 1; my Int $i; my $c = { $i = @a }; $c(); say $i｣
        => ｢Type check failed in assignment to $i; expected Int but got Array ([1])
  in block <unit> at -e line 1

｣,
    ｢my @a = 1; class A { has Int $!x; method m { $!x = @a; say $!x } }; A.new.m｣
        => ｢Type check failed in assignment to $!x; expected Int but got Array ([1])
  in method m at -e line 1
  in block <unit> at -e line 1

｣,
    ｢my @a = 1; my Int ($i, $j); ($i, $j) = @a, 1; say $i｣
        => ｢Type check failed in assignment to $i; expected Int but got Array ([1])
  in block <unit> at -e line 1

｣,
    ｢my @a = 1; my $i where Int = 1; $i = @a; say $i｣
        => ｢Type check failed in assignment to $i; expected <anon> but got Array ([1])
  in block <unit> at -e line 1

｣,
    ｢my @a = 1; sub f(Int $x is copy) { $x = @a; say $x }; f(1)｣
        => ｢Type check failed in assignment to $x; expected Int but got Array ([1])
  in sub f at -e line 1
  in block <unit> at -e line 1

｣,
    ｢my @a = 1; sub f($x is rw) { $x = @a; say $x }; my Int $z = 1; f($z)｣
        => ｢Type check failed in assignment to $z; expected Int but got Array ([1])
  in sub f at -e line 1
  in block <unit> at -e line 1

｣,
    ｢my @a = 1; my Int $i; my $r := $i; $r = @a; say $i｣
        => ｢Type check failed in assignment to $i; expected Int but got Array ([1])
  in block <unit> at -e line 1

｣,
    ｢my @a = 1; my Int:D $i = 1; $i = @a; say $i｣
        => ｢Type check failed in assignment to $i; expected Int:D but got Array ([1])
  in block <unit> at -e line 1

｣,
    ｢my @a = 1; class A { has Array $!x; method m { $!x = @a; @a.push(3); say $!x } }; A.new.m｣
        => ｢[1 3]
｣,
    ｢my @a = 1; class A { has Str() $!x; method m { $!x = @a; say $!x.raku } }; A.new.m｣
        => ｢"1"
｣,
    ｢my @a = 1; class A { has $!x where Int; method m { $!x = @a; say $!x.raku } }; A.new.m｣
        => ｢Type check failed in assignment to $!x; expected <anon> but got Array ([1])
  in method m at -e line 1
  in block <unit> at -e line 1

｣,
    ｢my $v = [1]; my Int $i; $i = $v; say $i｣
        => ｢Type check failed in assignment to $i; expected Int but got Array ([1])
  in block <unit> at -e line 1

｣,
    ｢my $v = {a=>1}; my Hash $i; $i = $v; $v<b> = 2; say $i.elems｣
        => ｢2
｣,
    ｢my $v = [1]; my Mu $i; $i = $v; $v.push(2); say $i｣
        => ｢[1 2]
｣,
    ｢my $v = [1]; my $i of Int; $i = $v; say $i｣
        => ｢Type check failed in assignment to $i; expected Int but got Array ([1])
  in block <unit> at -e line 1

｣,
    ｢sub f($x is rw) { $x = "a"; say $x }; my Int $z = 1; f($z)｣
        => ｢Type check failed in assignment to $z; expected Int but got Str ("a")
  in sub f at -e line 1
  in block <unit> at -e line 1

｣,
    ｢my Int $i; my $r := $i; $r = "a"; say $i｣
        => ｢Type check failed in assignment to $i; expected Int but got Str ("a")
  in block <unit> at -e line 1

｣,
    ｢my int $i; $i = "a"; say $i｣
        => ｢This type cannot unbox to a native integer: P6opaque, Str
  in block <unit> at -e line 1

｣,
    ｢class A { has $!x where Int; method m { $!x = "a"; say $!x.raku } }; A.new.m｣
        => ｢Type check failed in assignment to $!x; expected <anon> but got Str ("a")
  in method m at -e line 1
  in block <unit> at -e line 1

｣,
;

plan +@rows;

for @rows {
    my $proc = run $*EXECUTABLE, '-e', .key, :merge;
    is $proc.out.slurp(:close), .value, .key;
}
