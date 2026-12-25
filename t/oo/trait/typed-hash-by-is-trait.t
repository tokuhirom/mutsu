use Test;

# `my %h is Hash[V]` declares a typed hash, and a constant Map refuses stores.
# Each row is a program and everything it prints, the errors included.

my @rows =
    ｢my %h is Hash[Num, Str]; say %h.^name; say %h.WHAT.raku; say %h.isa(Hash[Num,Str]); say %h ~~ Hash[Num,Str]｣
        => ｢Hash[Num,Str]
Hash[Num,Str]
True
True
｣,
    ｢my %h := Hash[Num, Str].new; say %h.^name; say %h.WHAT.raku; say %h.isa(Hash[Num,Str]); say %h ~~ Hash[Num,Str]｣
        => ｢Hash[Num,Str]
Hash[Num,Str]
True
True
｣,
    ｢my Num %h{Str}; say %h.^name; say %h.WHAT.raku; say %h.isa(Hash[Num,Str]); say %h ~~ Hash[Num,Str]｣
        => ｢Hash[Num,Str]
Hash[Num,Str]
True
True
｣,
    ｢class A { has %.h is Hash[Num, Str] }; say A.new.h.WHAT.raku; say A.new.h.isa(Hash[Num,Str])｣
        => ｢Hash[Num,Str]
True
｣,
    ｢class A { has Num %.h{Str} }; say A.new.h.WHAT.raku; say A.new.h.isa(Hash[Num,Str])｣
        => ｢Hash[Num,Str]
True
｣,
    ｢my @a is Array[Int]; say @a.WHAT.raku; say @a.isa(Array[Int])｣
        => ｢Array[Int]
True
｣,
    ｢my %h is Hash[Int]; say %h.WHAT.raku; say %h.isa(Hash[Int])｣
        => ｢Hash[Int]
True
｣,
    ｢my Hash[Num, Str] $x .= new; say $x.isa(Hash[Num,Str]); say $x.^name｣
        => ｢True
Hash[Num,Str]
｣,
    ｢sub f { Hash[Num, Str].new }; say f().isa(Hash[Num,Str])｣
        => ｢True
｣,
    ｢my $x = Hash[Num:D, Str:D].new; say $x.isa(Hash[Num:D,Str:D]); say $x.WHAT === Hash[Num:D, Str:D]; say $x.WHAT.raku｣
        => ｢True
True
Hash[Num:D,Str:D]
｣,
    ｢my Hash[Num, Str] $x; say $x.^name; say $x.raku; say $x === Hash[Num,Str]｣
        => ｢Hash[Num,Str]
Hash[Num,Str]
True
｣,
    ｢my Hash[Num, Str] $x; say $x.new.^name｣
        => ｢Hash[Num,Str]
｣,
    ｢role R[::A, ::B] { }; my R[Int, Str] $x; say $x.^name; say $x === R[Int,Str]; say $x.new.^name｣
        => ｢R[Int,Str]
True
R[Int,Str]
｣,
    ｢role R[::A, ::B] { }; class C does R[Int, Str] { }; say C.^roles; say C ~~ R[Int, Str]; say C ~~ R[Int,Int]｣
        => ｢((R[Int,Str]))
True
False
｣,
    ｢class A { has Hash[Num, Str] $.x .= new }; say A.new.x.isa(Hash[Num,Str]); say A.new.x.^name｣
        => ｢True
Hash[Num,Str]
｣,
    ｢sub f(Hash[Num, Str] $x) { say $x.^name }; f(Hash[Num, Str].new)｣
        => ｢Hash[Num,Str]
｣,
    ｢sub f(Hash[Num, Str] $x) { say $x.^name }; f(Hash[Num,Int].new)｣
        => ｢Type check failed in binding to parameter '$x'; expected Hash[Num,Str] but got Hash[Num,Int]
  in sub f at -e line 1
  in block <unit> at -e line 1

｣,
    ｢my %h is Hash[Int, Int]; %h{1} = 3; say %h.keys[0].^name; %h<a> = 1｣
        => ｢Int
Type check failed in binding to parameter 'key'; expected Int but got Str ("a")
  in block <unit> at -e line 1

｣,
    ｢my %h is Hash[Int, Int] = 1 => 2; say %h.raku; say %h.^name｣
        => ｢(my Int %{Int} = 1 => 2)
Hash[Int,Int]
｣,
    ｢constant %k = Map.new((a => 1)); try { %k<b> = 2 }; say $!.message; say $!.^name｣
        => ｢Cannot add key 'b' to an immutable Map
X::AdHoc
｣,
    ｢constant %k = Map.new((a => 1)); try { %k<a> = 2 }; say $!.message; say $!.^name｣
        => ｢Cannot change key 'a' in an immutable Map
X::AdHoc
｣,
    ｢constant %k = Map.new((a => 1)); try { %k<b><c> = 1 }; say $!.message; say $!.^name｣
        => ｢Cannot modify an immutable Nil value
X::Assignment::RO
｣,
    ｢constant %k = Map.new((a => 1)); try { %k<a><c> = 1 }; say $!.message; say $!.^name｣
        => ｢Type Int does not support associative indexing.
X::AdHoc
｣,
    ｢constant %k = Map.new((a => 1)); try { %k<b c> = 1,2 }; say $!.message; say $!.^name｣
        => ｢Cannot add key 'b' to an immutable Map
X::AdHoc
｣,
    ｢constant %k = Map.new((a => 1)); try { %k<a>++ }; say $!.message; say $!.^name｣
        => ｢Cannot resolve caller postfix:<++>(Int:D); the following candidates
match the type but require mutable arguments:
    (Mu:D $a is rw)
    (Int:D $a is rw --> Int:D)
    (int $a is rw --> int)
    (uint $a is rw --> uint)
    (num $a is rw --> num)

The following do not match for other reasons:
    (Bool:D $a is rw)
    (Bool:U $a is rw --> Bool::False)
    (Mu:U $a is rw)
    (Num:D $a is rw)
    (Num:U $a is rw --> 0e0)
X::Multi::NoMatch
｣,
    ｢constant %k = Map.new((a => 1)); try { %k<b> := 2 }; say $!.message; say $!.^name｣
        => ｢Cannot bind to Map
X::Bind
｣,
    ｢constant %k = Map.new((a => 1)); try { %k<b>:delete }; say $!.message; say $!.^name｣
        => ｢Can not remove values from a Map
X::AdHoc
｣,
    ｢my $k = Map.new((a => 1)); try { $k<b> = 2 }; say $!.message; try { $k<a> = 2 }; say $!.message; try { $k<b><c> = 2 }; say $!.message｣
        => ｢Cannot add key 'b' to an immutable Map
Cannot change key 'a' in an immutable Map
Cannot modify an immutable Nil value
｣,
    ｢my %k is Map = a => 1; try { %k<b> = 2 }; say $!.message; try { %k<a> = 2 }; say $!.message; try { %k<b><c> = 2 }; say $!.message｣
        => ｢Cannot add key 'b' to an immutable Map
Cannot change key 'a' in an immutable Map
Cannot modify an immutable Nil value
｣,
    ｢constant %k = Map.new((a => 1)); try { %k = b => 2 }; say $!.message; say $!.^name｣
        => ｢Cannot modify an immutable Map (Map.new((a => 1)))
X::Assignment::RO
｣,
    ｢constant %h = a => 1; try { %h<b> = 2 }; say $!.message; say %h.^name｣
        => ｢Cannot modify an immutable Nil value
Pair
｣,
    ｢constant %h = {a => 1}; %h<b> = 2; say %h.^name; say %h｣
        => ｢Hash
{a => 1, b => 2}
｣,
    ｢constant @a = 1,2; try { @a[0] = 2 }; say $!.message; try { @a[5] = 2 }; say $!.message｣
        => ｢Cannot modify an immutable List ((1 2))
Cannot modify an immutable List ((1 2))
｣,
    ｢constant K = Map.new((a => 1)); try { K<b> = 2 }; say $!.message; try { K<a> = 2 }; say $!.message｣
        => ｢Cannot add key 'b' to an immutable Map
Cannot change key 'a' in an immutable Map
｣,
    ｢my \K = Map.new((a => 1)); try { K<b> = 2 }; say $!.message; try { K<a> = 2 }; say $!.message; try { K<b><c> = 2 }; say $!.message｣
        => ｢Cannot add key 'b' to an immutable Map
Cannot change key 'a' in an immutable Map
Cannot modify an immutable Nil value
｣,
    ｢constant %k = (a => 1, b => 2); say %k.^name; try { %k<a> = 2 }; say $!.message; try { %k<z> = 2 }; say $!.message;  try { %k<z> := 2 }; say $!.message｣
        => ｢Map
Cannot change key 'a' in an immutable Map
Cannot add key 'z' to an immutable Map
Cannot bind to Map
｣,
    ｢constant %k = a => 1, b => 2; say %k.^name; try { %k<a> = 2 }; say $!.message; try { %k<z> = 2 }; say $!.message;  try { %k<z><y> = 2 }; say $!.message｣
        => ｢Map
Cannot change key 'a' in an immutable Map
Cannot add key 'z' to an immutable Map
Cannot modify an immutable Nil value
｣,
    ｢constant %k = a => 1; say %k.^name; try { %k<a> = 2 }; say $!.message; try { %k<z> = 2 }; say $!.message｣
        => ｢Pair
Cannot modify an immutable Int (1)
Cannot modify an immutable Nil value
｣,
;

plan +@rows;

for @rows {
    my $proc = run $*EXECUTABLE, '-e', .key, :merge;
    is $proc.out.slurp(:close), .value, .key;
}
