use Test;

# The text of a failed type check: the hint about typed arrays and hashes, and its line breaks.
# Each row is a program and everything it prints, the errors included.

my @rows =
    ｢my Array[Int] $x = [1]｣
        => ｢Type check failed in assignment to $x; expected Array[Int] but got Array ([1]). You have to pass an explicitly
typed array, not one that just might happen to contain elements of the
correct type.
  in block <unit> at -e line 1

｣,
    ｢my Array[Array] $x = [1]｣
        => ｢Type check failed in assignment to $x; expected Array[Array] but got Array ([1]). Did you mean to expect an
array of Arrays?
  in block <unit> at -e line 1

｣,
    ｢my Hash[Int] $x = {a => 1}｣
        => ｢Type check failed in assignment to $x; expected Hash[Int] but got Hash. You have to pass an explicitly typed
hash, not one that just might happen to contain elements of the correct
type.
  in block <unit> at -e line 1

｣,
    ｢my Positional $x = 5｣
        => ｢Type check failed in assignment to $x; expected Positional but got Int (5)
  in block <unit> at -e line 1

｣,
    ｢my Array $x = (1,2)｣
        => ｢Type check failed in assignment to $x; expected Array but got List ((1, 2)). You have to pass an explicitly
typed array, not one that just might happen to contain elements of the
correct type.
  in block <unit> at -e line 1

｣,
    ｢class A { has Array[Int] $.p }; A.new(p => [1])｣
        => ｢Type check failed in assignment to $!p; expected Array[Int] but got Array ([1]). You have to pass an explicitly
typed array, not one that just might happen to contain elements of the
correct type.
  in block <unit> at -e line 1

｣,
    ｢subset E of Hash where { .elems > 1 }; my E $x = {a => 1}｣
        => ｢Type check failed in assignment to $x; expected E but got Hash. You have to pass an explicitly typed hash, not
one that just might happen to contain elements of the correct type.
  in block <unit> at -e line 1

｣,
    ｢my Array[Int] @x = [1],｣
        => ｢Type check failed for an element of @x; expected Array[Int] but got Array ([1]). You have to pass an explicitly
typed array, not one that just might happen to contain elements of the
correct type.
  in block <unit> at -e line 1

｣,
    ｢my Array[Int] $x := [1]｣
        => ｢Type check failed in binding; expected Array[Int] but got Array ([1]). You have to pass an explicitly
typed array, not one that just might happen to contain elements of the
correct type.
  in block <unit> at -e line 1

｣,
    ｢sub f(--> Array[Int]) { [1] }; f｣
        => ｢Type check failed for return value; expected Array[Int] but got Array ([1]). You have to pass an explicitly
typed array, not one that just might happen to contain elements of the
correct type.
  in sub f at -e line 1
  in block <unit> at -e line 1

｣,
    ｢my Hash[Int] $x = 5｣
        => ｢Type check failed in assignment to $x; expected Hash[Int] but got Int
  in block <unit> at -e line 1

｣,
    ｢my Associative $x = [1,2]｣
        => ｢Type check failed in assignment to $x; expected Associative but got Array. You have to pass an explicitly
typed hash, not one that just might happen to contain elements of the
correct type.
  in block <unit> at -e line 1

｣,
    ｢class ThisIsAVeryLongClassNameIndeed::WithAnotherPart::AndAThird { }; my ThisIsAVeryLongClassNameIndeed::WithAnotherPart::AndAThird $x = "some text here"｣
        => ｢Type check failed in assignment to $x; expected ThisIsAVeryLongClassNameIndeed::WithAnotherPart::AndAThird but
got Str ("some text here")
  in block <unit> at -e line 1

｣,
    ｢my Int $x = "a b c d e f g h i j k l m n o p q r s t u v w x y z a b c d e f g h i j k l m n o p q r s t"｣
        => ｢Type check failed in assignment to $x; expected Int but got Str ("a b c d e f g h i j...)
  in block <unit> at -e line 1

｣,
    ｢my Array $x = 5｣
        => ｢Type check failed in assignment to $x; expected Array but got Int (5)
  in block <unit> at -e line 1

｣,
    ｢my Hash $x = [1]｣
        => ｢Type check failed in assignment to $x; expected Hash but got Array. You have to pass an explicitly typed hash,
not one that just might happen to contain elements of the correct type.
  in block <unit> at -e line 1

｣,
    ｢my Hash $x = 5｣
        => ｢Type check failed in assignment to $x; expected Hash but got Int
  in block <unit> at -e line 1

｣,
    ｢my Array $x = {a => 1}｣
        => ｢Type check failed in assignment to $x; expected Array but got Hash ({:a(1)}). You have to pass an explicitly
typed array, not one that just might happen to contain elements of the
correct type.
  in block <unit> at -e line 1

｣,
    ｢my Array $x = "a"｣
        => ｢Type check failed in assignment to $x; expected Array but got Str ("a")
  in block <unit> at -e line 1

｣,
    ｢my Array[Int] $x = 1..3｣
        => ｢Type check failed in assignment to $x; expected Array[Int] but got Range (1..3). You have to pass an
explicitly typed array, not one that just might happen to contain
elements of the correct type.
  in block <unit> at -e line 1

｣,
    ｢my List $x = 5｣
        => ｢Type check failed in assignment to $x; expected List but got Int (5)
  in block <unit> at -e line 1

｣,
    ｢my List $x = 1..3｣
        => ｢Type check failed in assignment to $x; expected List but got Range (1..3). You have to pass an explicitly
typed array, not one that just might happen to contain elements of the
correct type.
  in block <unit> at -e line 1

｣,
    ｢my List $x = {a => 1}｣
        => ｢Type check failed in assignment to $x; expected List but got Hash ({:a(1)}). You have to pass an explicitly
typed array, not one that just might happen to contain elements of the
correct type.
  in block <unit> at -e line 1

｣,
    ｢my Range $x = (1,2)｣
        => ｢Type check failed in assignment to $x; expected Range but got List ((1, 2)). You have to pass an explicitly
typed array, not one that just might happen to contain elements of the
correct type.
  in block <unit> at -e line 1

｣,
    ｢my Array[Int] $x = Array｣
        => ｢Type check failed in assignment to $x; expected Array[Int] but got Array (Array). You have to pass an
explicitly typed array, not one that just might happen to contain
elements of the correct type.
  in block <unit> at -e line 1

｣,
    ｢my Array[Int] $x = Array[Str].new("a")｣
        => ｢Type check failed in assignment to $x; expected Array[Int] but got Array[Str] (Array[Str].new("a"))
  in block <unit> at -e line 1

｣,
    ｢my Positional $x = {a=>1}｣
        => ｢Type check failed in assignment to $x; expected Positional but got Hash ({:a(1)}). You have to pass an
explicitly typed array, not one that just might happen to contain
elements of the correct type.
  in block <unit> at -e line 1

｣,
    ｢my Associative $x = 5｣
        => ｢Type check failed in assignment to $x; expected Associative but got Int
  in block <unit> at -e line 1

｣,
    ｢my Pair $x = {a => 1}｣
        => ｢Type check failed in assignment to $x; expected Pair but got Hash. You have to pass an explicitly typed hash,
not one that just might happen to contain elements of the correct type.
  in block <unit> at -e line 1

｣,
    ｢my Set $x = (1,2)｣
        => ｢Type check failed in assignment to $x; expected Set but got List. You have to pass an explicitly typed hash,
not one that just might happen to contain elements of the correct type.
  in block <unit> at -e line 1

｣,
    ｢my Blob $x = (1,2)｣
        => ｢Type check failed in assignment to $x; expected Blob but got List ((1, 2)). You have to pass an explicitly
typed array, not one that just might happen to contain elements of the
correct type.
  in block <unit> at -e line 1

｣,
    ｢my Array[Int] $x := Array[Str].new("a")｣
        => ｢Type check failed in binding; expected Array[Int] but got Array[Str] (Array[Str].new("a"))
  in block <unit> at -e line 1

｣,
    ｢my Hash[Int] $x := {a => 1}｣
        => ｢Type check failed in binding; expected Hash[Int] but got Hash. You have to pass an explicitly typed
hash, not one that just might happen to contain elements of the correct
type.
  in block <unit> at -e line 1

｣,
    ｢my Array:D $x = Nil｣
        => ｢Type check failed in assignment to $x; expected Array:D but got Array (Array). You have to pass an explicitly
typed array, not one that just might happen to contain elements of the
correct type. (perhaps Nil was assigned to a :D which had no default?)
  in block <unit> at -e line 1

｣,
    ｢class A { has Hash $.h }; A.new(h => [1])｣
        => ｢Type check failed in assignment to $!h; expected Hash but got Array. You have to pass an explicitly typed hash,
not one that just might happen to contain elements of the correct type.
  in block <unit> at -e line 1

｣,
    ｢class A { has Array $.h is rw }; my $a = A.new; $a.h = {a => 1}｣
        => ｢Type check failed in assignment to $!h; expected Array but got Hash ({:a(1)}). You have to pass an explicitly
typed array, not one that just might happen to contain elements of the
correct type.
  in block <unit> at -e line 1

｣,
    ｢my %h{Int} of Array; %h{1} = (1,2)｣
        => ｢Type check failed for an element of %h; expected Array but got List ((1, 2)). You have to pass an explicitly
typed array, not one that just might happen to contain elements of the
correct type.
  in block <unit> at -e line 1

｣,
    ｢my Array @a; @a[0] = (1,2)｣
        => ｢Type check failed for an element of @a; expected Array but got List ((1, 2)). You have to pass an explicitly
typed array, not one that just might happen to contain elements of the
correct type.
  in block <unit> at -e line 1

｣,
    ｢my Hash %h; %h<a> = (1,2)｣
        => ｢Type check failed for an element of %h; expected Hash but got List. You have to pass an explicitly typed hash,
not one that just might happen to contain elements of the correct type.
  in block <unit> at -e line 1

｣,
    ｢my Hash %h; %h<a> = 5｣
        => ｢Type check failed for an element of %h; expected Hash but got Int
  in block <unit> at -e line 1

｣,
    ｢sub f(--> Hash) { [1] }; f｣
        => ｢Type check failed for return value; expected Hash but got Array. You have to pass an explicitly typed hash,
not one that just might happen to contain elements of the correct type.
  in sub f at -e line 1
  in block <unit> at -e line 1

｣,
    ｢sub f(--> Array) { (1,2) }; f｣
        => ｢Type check failed for return value; expected Array but got List ((1, 2)). You have to pass an explicitly
typed array, not one that just might happen to contain elements of the
correct type.
  in sub f at -e line 1
  in block <unit> at -e line 1

｣,
    ｢sub f(--> Array) { 5 }; f｣
        => ｢Type check failed for return value; expected Array but got Int (5)
  in sub f at -e line 1
  in block <unit> at -e line 1

｣,
    ｢sub f(--> List) { {a => 1} }; f｣
        => ｢Type check failed for return value; expected List but got Hash ({:a(1)}). You have to pass an explicitly
typed array, not one that just might happen to contain elements of the
correct type.
  in sub f at -e line 1
  in block <unit> at -e line 1

｣,
    ｢sub f($x --> Hash) { $x }; f 5｣
        => ｢Type check failed for return value; expected Hash but got Int
  in sub f at -e line 1
  in block <unit> at -e line 1

｣,
    ｢sub f(Array() $x --> Hash) { $x }; f 5｣
        => ｢Type check failed for return value; expected Hash but got Array. You have to pass an explicitly typed hash,
not one that just might happen to contain elements of the correct type.
  in sub f at -e line 1
  in block <unit> at -e line 1

｣,
    ｢try { my Array[Int] $x = [1] }; say $!.got.raku, $!.expected.raku, $!.symbol｣
        => ｢[1]Array[Int]$x
｣,
    ｢sub f(Array[Int] $x) { }; f Array[Str].new("a")｣
        => ｢Type check failed in binding to parameter '$x'; expected Array[Int] but got Array[Str] (Array[Str].new("a"))
  in sub f at -e line 1
  in block <unit> at -e line 1

｣,
    ｢my Str @a = "a"; my Int $x = @a｣
        => ｢Type check failed in assignment to $x; expected Int but got Array[Str] (Array[Str].new("a"))
  in block <unit> at -e line 1

｣,
    ｢my Int %a = a => 1; my Str $x = %a｣
        => ｢Type check failed in assignment to $x; expected Str but got Hash[Int] ((my Int % = :a(1)))
  in block <unit> at -e line 1

｣,
    ｢my %a{Int} = 1 => 1; my Str $x = %a｣
        => ｢Type check failed in assignment to $x; expected Str but got Hash[Any,Int] ((my Any %{Int} = 1 =...)
  in block <unit> at -e line 1

｣,
    ｢sub f(--> Int) { my Str @ = "a" }; f｣
        => ｢Type check failed for return value; expected Int but got Array[Str] (Array[Str].new("a"))
  in sub f at -e line 1
  in block <unit> at -e line 1

｣,
    ｢sub f(--> Int) { "a" }; f｣
        => ｢Type check failed for return value; expected Int but got Str ("a")
  in sub f at -e line 1
  in block <unit> at -e line 1

｣,
    ｢sub f(--> Int) { return "a" }; f｣
        => ｢Type check failed for return value; expected Int but got Str ("a")
  in sub f at -e line 1
  in block <unit> at -e line 1

｣,
    ｢sub f($x --> Int) { return $x }; f "a"｣
        => ｢Type check failed for return value; expected Int but got Str ("a")
  in sub f at -e line 1
  in block <unit> at -e line 1

｣,
    ｢class A { method m(--> Int) { "a" } }; A.m｣
        => ｢Type check failed for return value; expected Int but got Str ("a")
  in method m at -e line 1
  in block <unit> at -e line 1

｣,
    ｢my &c = sub (--> Int) { "a" }; c()｣
        => ｢Type check failed for return value; expected Int but got Str ("a")
  in sub  at -e line 1
  in block <unit> at -e line 1

｣,
    ｢my &c = -> --> Int { "a" }; c()｣
        => ｢Type check failed for return value; expected Int but got Str ("a")
  in block <unit> at -e line 1

｣,
    ｢multi f($x --> Int) { "a" }; f 1｣
        => ｢Type check failed for return value; expected Int but got Str ("a")
  in sub f at -e line 1
  in block <unit> at -e line 1

｣,
    ｢sub g(--> Int) { "a" }; sub f { g }; f｣
        => ｢Type check failed for return value; expected Int but got Str ("a")
  in sub g at -e line 1
  in sub f at -e line 1
  in block <unit> at -e line 1

｣,
;

plan +@rows;

for @rows {
    my $proc = run $*EXECUTABLE, '-e', .key, :merge;
    is $proc.out.slurp(:close), .value, .key;
}
