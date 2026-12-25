use Test;

# The frames of a backtrace: blocks, EVAL, and warnings on one line.
# Each row is a program and everything it prints, the errors included.

my @rows =
    ｢say (sub { my $b = Backtrace.new; $b.gist })()｣
        => ｢Backtrace(3 frames)
｣,
    ｢say Backtrace.new.list.elems｣
        => ｢2
｣,
    ｢say Backtrace.new.Str｣
        => ｢  in block <unit> at -e line 1

｣,
    ｢sub f { say Backtrace.new.Str }; f｣
        => ｢  in sub f at -e line 1
  in block <unit> at -e line 1

｣,
    ｢sub f { say Backtrace.new.list.map(*.subname).raku }; f｣
        => ｢("new", "f", "<unit>").Seq
｣,
    ｢sub f { EVAL 'say Backtrace.new.Str' }; f｣
        => ｢  in sub f at -e line 1
  in block <unit> at -e line 1

｣,
    ｢sub f { EVAL 'die "x"' }; f｣
        => ｢x
  in sub f at -e line 1
  in block <unit> at -e line 1

｣,
    ｢sub f { EVAL 'sub g { die "x" }; g()' }; f｣
        => ｢x
  in sub g at EVAL_0 line 1
  in sub f at -e line 1
  in block <unit> at -e line 1

｣,
    ｢sub f is rw is rw { my $ = 3 }; say 1｣
        => ｢Potential difficulties:
    Duplicate 'is rw' trait
    at -e:1
    ------> sub <HERE>f is rw is rw { my $ = 3 }; say 1
1
｣,
    ｢multi trait_mod:<is>(Routine $r, :$times!) { say $times }; sub f is times(2) is times(5) { }; say 1｣
        => ｢2
5
1
｣,
    ｢class A is rw is rw { }; say 1｣
        => ｢Potential difficulties:
    Duplicate 'is rw' trait
    at -e:1
    ------> class <HERE>A is rw is rw { }; say 1
1
｣,
    ｢sub f($x is rw is rw) { }; say 1｣
        => ｢Potential difficulties:
    Duplicate 'is rw' trait
    at -e:1
    ------> sub f(<HERE>$x is rw is rw) { }; say 1
1
｣,
    ｢class A { has $.x is rw is rw }; say 1｣
        => ｢Potential difficulties:
    Duplicate 'is rw' trait
    at -e:1
    ------> class A { has <HERE>$.x is rw is rw }; say 1
1
｣,
    ｢sub f is pure is pure { }; say 1｣
        => ｢Potential difficulties:
    Duplicate 'is pure' trait
    at -e:1
    ------> sub <HERE>f is pure is pure { }; say 1
1
｣,
    ｢sub f is export is export { }; say 1｣
        => ｢Potential difficulties:
    Duplicate 'is export' trait
    at -e:1
    ------> sub <HERE>f is export is export { }; say 1
1
｣,
    ｢my $x is default(1) is default(2); say $x｣
        => ｢Potential difficulties:
    Duplicate 'is default' trait
    at -e:1
    ------> my <HERE>$x is default(1) is default(2); say $x
2
｣,
    ｢multi trait_mod:<is>(Variable $r, :$times!) { say $times }; my $x is times(2) is times(5); say 1｣
        => ｢2
5
1
｣,
    ｢subset E of Array where { .elems > 1 }; my E $x = [1]; say $x｣
        => ｢Type check failed in assignment to $x; expected E but got Array ([1]). You have to pass an explicitly typed
array, not one that just might happen to contain elements of the correct
type.
  in block <unit> at -e line 1

｣,
    ｢subset S of Int where * > 3; my S $x; say $x.raku｣
        => ｢S
｣,
    ｢role R[::T] { has T @.a; }; class C does R[Int] { }; say C.new(a => [1,2]).a.^name｣
        => ｢Array[Int]
｣,
    ｢role R { has Array[Rat:D] $.a; has Hash[Num:D, Str:D] $.h }; class C does R { }; say C.new(a => Array[Rat:D].new(1.5)).a.raku｣
        => ｢Array[Rat:D].new(1.5)
｣,
    ｢constant @a = [1,2,3]; say @a.raku｣
        => ｢[1, 2, 3]
｣,
    ｢constant @a = Array[Int].new(1,2); say @a.raku｣
        => ｢Array[Int].new(1, 2)
｣,
    ｢sub f(Array(Any) $x) { say $x.raku }; f((1,2))｣
        => ｢$[1, 2]
｣,
    ｢sub f(Array() $x) { say $x.raku }; f((1,2))｣
        => ｢$[1, 2]
｣,
    ｢sub f(List(Any) $x) { say $x.raku }; f([1,2])｣
        => ｢$[1, 2]
｣,
    ｢my Array(Any) $x = (1,2); say $x.raku｣
        => ｢$[1, 2]
｣,
    ｢my $r = try EVAL '{ return 5 }; 6'; say $r.raku, $!.defined｣
        => ｢AnyTrue
｣,
    ｢my $r = try EVAL '{ return 5 }(); 6'; say $r.raku, $!.defined｣
        => ｢AnyTrue
｣,
    ｢sub f { my $r = try EVAL '{ return 5 }(); 6'; say $r.raku; 9 }; say f()｣
        => ｢5
｣,
    ｢sub f { my $r = try EVAL 'return 5; 6'; say $r.raku; 9 }; say f()｣
        => ｢5
｣,
    ｢(-> { die "c" })()｣
        => ｢c
  in block <unit> at -e line 1

｣,
    ｢my &c = { die "c" }; c()｣
        => ｢c
  in block <unit> at -e line 1

｣,
    ｢sub f(&c) { c() }; f sub { die "x" }｣
        => ｢x
  in sub  at -e line 1
  in sub f at -e line 1
  in block <unit> at -e line 1

｣,
    ｢sub f { (1,2).map({ die "x" }).sink }; f｣
        => ｢x
  in sub f at -e line 1
  in block <unit> at -e line 1

｣,
    ｢(1,2).map({ die "x" }).sink｣
        => ｢x
  in block <unit> at -e line 1

｣,
    ｢for 1,2 { die "x" }｣
        => ｢x
  in block <unit> at -e line 1

｣,
    ｢sub f { for 1,2 { die "x" } }; f｣
        => ｢x
  in sub f at -e line 1
  in block <unit> at -e line 1

｣,
    ｢sub f { for 1,2 { if 1 { die "x" } } }; f｣
        => ｢x
  in sub f at -e line 1
  in block <unit> at -e line 1

｣,
    ｢sub f { my &c = { die "c" }; c() }; f｣
        => ｢c
  in sub f at -e line 1
  in block <unit> at -e line 1

｣,
    ｢my @a = 1,2; @a.sort({ die "x" })｣
        => ｢x
  in block <unit> at -e line 1

｣,
    ｢(1,2).first({ die "x" })｣
        => ｢x
  in block <unit> at -e line 1

｣,
    ｢sub f { { die "x" } }; f｣
        => ｢x
  in sub f at -e line 1
  in block <unit> at -e line 1

｣,
    ｢my &c = *.foo; c(1)｣
        => ｢No such method 'foo' for invocant of type 'Int'
  in block <unit> at -e line 1

｣,
    ｢my &a = anon sub b { die "x" }; a()｣
        => ｢x
  in sub b at -e line 1
  in block <unit> at -e line 1

｣,
    ｢react { whenever Supply.from-list(1) { die "x" } }｣
        => ｢A react block:
  in block <unit> at -e line 1

Died because of the exception:
    x
      in block <unit> at -e line 1

｣,
    ｢supply { die "x" }.tap｣
        => ｢x
  in block <unit> at -e line 1

｣,
    ｢say Backtrace.new.gist｣
        => ｢Backtrace(2 frames)
｣,
    ｢sub f { say Backtrace.new.gist }; f｣
        => ｢Backtrace(3 frames)
｣,
    ｢sub f { say Backtrace.new(1).Str }; f｣
        => ｢  in sub f at -e line 1
  in block <unit> at -e line 1

｣,
    ｢sub f { say Backtrace.new(2).Str }; f｣
        => ｢  in block <unit> at -e line 1

｣,
    ｢sub f { say Backtrace.new(3).Str }; f｣
        => ｢
｣,
    ｢sub f { say Backtrace.new(0).list.map({.subname~.line}) }; f｣
        => ｢(new98 f1 <unit>1)
｣,
    ｢sub f { say Backtrace.new(1).list.map({.subname~.line}) }; f｣
        => ｢(f1 <unit>1)
｣,
    ｢sub f { EVAL 'say Backtrace.new.list.map({.subname~"|"~.file~.line})' }; f｣
        => ｢(new|SETTING::src/core.c/Backtrace.rakumod95 <unit>|EVAL_01 EVAL|SETTING::src/core.c/ForeignCode.rakumod199 f|-e1 <unit>|-e1)
｣,
    ｢EVAL 'die "x"'｣
        => ｢x
  in block <unit> at -e line 1

｣,
    ｢EVAL "\n\ndie 'x'"｣
        => ｢x
  in block <unit> at -e line 3

｣,
    ｢EVAL "\n\nsub z \{ die 'x' }; z"｣
        => ｢x
  in sub z at EVAL_0 line 3
  in block <unit> at -e line 3

｣,
    ｢sub f { EVAL "\n\nsub z \{ die 'x' }; z" }; f｣
        => ｢x
  in sub z at EVAL_0 line 3
  in sub f at -e line 3
  in block <unit> at -e line 1

｣,
    ｢try EVAL 'die "x"'; say $!.backtrace.list.map({.subname~'|'~.file~.line})｣
        => ｢(throw|SETTING::src/core.c/Exception.rakumod65 die|SETTING::src/core.c/control.rakumod253 <unit>|EVAL_01 EVAL|SETTING::src/core.c/ForeignCode.rakumod199 |-e1 <unit>|-e1)
｣,
    ｢EVAL 'EVAL q[die "x"]'｣
        => ｢x
  in block <unit> at EVAL_0 line 1
  in block <unit> at -e line 1

｣,
    ｢EVAL 'for 1 { die "x" }'｣
        => ｢x
  in block <unit> at -e line 1

｣,
    ｢EVAL 'warn "x"'｣
        => ｢x
  in block <unit> at EVAL_0 line 1
｣,
    ｢sub f { EVAL 'warn "x"' }; f｣
        => ｢x
  in block <unit> at EVAL_0 line 1
｣,
    ｢sub f { EVAL 'sub { die "x" }' }; f()()｣
        => ｢x
  in sub  at EVAL_0 line 1
  in block <unit> at -e line 1

｣,
    ｢sub f { EVAL '{ die "x" }' }; f()()｣
        => ｢x
  in sub f at -e line 1
  in block <unit> at -e line 1

｣,
    ｢sub f { EVAL 'die "x"' }; try f; say $!.backtrace.outer-caller-idx(2); say $!.backtrace.next-interesting-index(2)｣
        => ｢[4]
4
｣,
    ｢EVAL "\nwarn 'x'"｣
        => ｢x
  in block <unit> at EVAL_0 line 2
｣,
    ｢sub f { EVAL "\nwarn 'x'" }; f｣
        => ｢x
  in block <unit> at EVAL_0 line 2
｣,
    ｢sub f { warn 'x' }; EVAL "\nf"｣
        => ｢x
  in sub f at -e line 1
｣,
    ｢EVAL "\nsub f \{ warn 'x' }; f"｣
        => ｢x
  in sub f at EVAL_0 line 2
｣,
    ｢EVAL "\nnote 5; fail 'x'"｣
        => ｢5
x
  in block <unit> at -e line 2

｣,
    ｢sub f { EVAL "\nfail 'x'" }; f｣
        => ｢x
  in sub f at -e line 2
  in block <unit> at -e line 1

｣,
    ｢my $x; EVAL "\n~\$x"｣
        => ｢Use of uninitialized value $x of type Any in string context.
Methods .^name, .raku, .gist, or .say can be used to stringify it to something meaningful.
  in block <unit> at EVAL_0 line 2
｣,
    ｢sub f { EVAL "\nmy Int \$x = 'a'" }; f｣
        => ｢Type check failed in assignment to $x; expected Int but got Str ("a")
  in sub f at -e line 2
  in block <unit> at -e line 1

｣,
    ｢sub f { my $x; ~$x }; f｣
        => ｢Use of uninitialized value $x of type Any in string context.
Methods .^name, .raku, .gist, or .say can be used to stringify it to something meaningful.
  in sub f at -e line 1
｣,
    ｢sub g { my $x; ~$x }; sub f { g }; f｣
        => ｢Use of uninitialized value $x of type Any in string context.
Methods .^name, .raku, .gist, or .say can be used to stringify it to something meaningful.
  in sub g at -e line 1
｣,
    ｢class A { method m { my $x; "$x" } }; sub f { A.m }; f｣
        => ｢Use of uninitialized value $x of type Any in string context.
Methods .^name, .raku, .gist, or .say can be used to stringify it to something meaningful.
  in method m at -e line 1
｣,
    ｢sub f { for 1 { my $x; "$x" } }; f｣
        => ｢Use of uninitialized value $x of type Any in string context.
Methods .^name, .raku, .gist, or .say can be used to stringify it to something meaningful.
  in sub f at -e line 1
｣,
    ｢for 1 { my $x; "$x" }｣
        => ｢Use of uninitialized value $x of type Any in string context.
Methods .^name, .raku, .gist, or .say can be used to stringify it to something meaningful.
  in block <unit> at -e line 1
｣,
    ｢sub f(&c) { c }; f { my $x; "$x" }｣
        => ｢Use of uninitialized value $x of type Any in string context.
Methods .^name, .raku, .gist, or .say can be used to stringify it to something meaningful.
  in block  at -e line 1
｣,
    ｢sub f { "abc".substr(1) ~ Nil }; f｣
        => ｢Use of Nil in string context
  in sub f at -e line 1
｣,
    ｢warn "a\nb"｣
        => ｢a
b
  in block <unit> at -e line 1
｣,
    ｢sub s1 { sub s2 { fail("foo") }; s2(); CATCH { default { say .gist } } }; s1()｣
        => ｢foo
  in sub s2 at -e line 1
  in sub s1 at -e line 1
  in block <unit> at -e line 1

｣,
    ｢EVAL 'sub s1 { sub s2 { fail("foo") }; s2(); CATCH { default { say .gist } } }; s1()'｣
        => ｢foo
  in sub s2 at EVAL_0 line 1
  in sub s1 at EVAL_0 line 1
  in block <unit> at -e line 1

｣,
    ｢my %h = a => 1; my $l; my $r = ?(try { $l = %h; 1 }); say $r｣
        => ｢True
｣,
    ｢my List $l; my $x = [1]; say ?(try { $l = $x; 1 }); say $x ~~ List｣
        => ｢True
True
｣,
    ｢my List $l = [1]; say $l.raku｣
        => ｢$[1]
｣,
    ｢my List $l = {a => 1}｣
        => ｢Type check failed in assignment to $l; expected List but got Hash ({:a(1)}). You have to pass an explicitly
typed array, not one that just might happen to contain elements of the
correct type.
  in block <unit> at -e line 1

｣,
    ｢my Hash $l = {a => 1}; say $l.raku｣
        => ｢${:a(1)}
｣,
    ｢my Code $k = -> { 1 }; say $k.defined｣
        => ｢True
｣,
    ｢my Positional $l = (1,2); say $l.raku｣
        => ｢$(1, 2)
｣,
    ｢my Associative $l = (a=>1); say $l.raku｣
        => ｢:a(1)
｣,
    ｢my Associative $l = {a=>1}; say $l.raku｣
        => ｢${:a(1)}
｣,
    ｢my Iterable $l = (1,2).Seq; say $l.^name｣
        => ｢Seq
｣,
    ｢my List $l; my $v = (1,2); $l = $v; say $l.raku｣
        => ｢$(1, 2)
｣,
    ｢my Int $i; say ?(try { $i = Array; 1 }), $i.raku｣
        => ｢FalseInt
｣,
    ｢my Array $l; say ?(try { $l = List; 1 }), $l.raku｣
        => ｢FalseArray
｣,
    ｢my List $l; say ?(try { $l = Array; 1 }), $l.raku｣
        => ｢TrueArray
｣,
    ｢role Box[::T] { has T $.v; method put(T $new) { $!v = $new; self }; method kind { T } }; class IB does Box[Int] { }; say (try IB.new.put(-3)); say IB ~~ Box[Int], IB !~~ Box[Str], IB ~~ Box｣
        => ｢IB.new(v => -3)
TrueTrueTrue
｣,
    ｢role Box[::T] { has T $.v; method kind { T } }; class IB does Box[Int] { }; class SB does Box[Str] { }; say SB.kind; say IB.kind; say (try SB.new(v => "a")); say (try SB.new(v => 1))｣
        => ｢(Str)
(Int)
SB.new(v => "a")
Nil
｣,
    ｢my role R[::TV] { has @.a is Array[TV] }; my class C does R[Rat:D] {}; say C.new.a.raku, C.new.a.WHAT.raku｣
        => ｢Array[Rat:D].new()Array[Rat:D]
｣,
    ｢my role S[::TV, ::TK] { has %.h is Hash[TV, TK] }; my class D does S[Num:D, Str:D] {}; say D.new.h.raku; say D.new.h.WHAT.raku; say D.new.h.isa(Hash[Num:D, Str:D])｣
        => ｢(my Num:D %{Str:D})
Hash[Num:D,Str:D]
True
｣,
    ｢constant @k = -5,; @k.push(1)｣
        => ｢Cannot call 'push' on an immutable 'List'
  in block <unit> at -e line 1

｣,
    ｢my $x = 3; say EVAL "my constant @k = (-5,); \@k.push(1); 'lived'"｣
        => ｢Cannot call 'push' on an immutable 'List'
  in block <unit> at -e line 1

｣,
    ｢constant %k = Map.new((a => 1)); say %k.^name; %k<b> = 2｣
        => ｢Map
Cannot add key 'b' to an immutable Map
  in block <unit> at -e line 1

｣,
    ｢constant @k = (1,2); say @k.^name｣
        => ｢List
｣,
    ｢constant @k = [1,2]; say @k.^name; @k.push(3); say @k｣
        => ｢Array
[1 2 3]
｣,
    ｢constant %k = a => 1; say %k.^name｣
        => ｢Pair
｣,
    ｢return 5｣
        => ｢Attempt to return outside of any Routine
  in block <unit> at -e line 1

｣,
    ｢sub f(Array(Any) $v) { $v }; say f((1,2)).raku; say f(((1,2),).head).raku; my $x = (1,2); say f($x).raku; say f($(1,2)).raku｣
        => ｢$[1, 2]
$[1, 2]
$[1, 2]
$[1, 2]
｣,
    ｢my $t = ((1,2), True).item; my ($x, $m) = $t.list; sub f(Array(Any) $v) { $v }; say f($x).raku; say $x.raku; say $x.Array.raku｣
        => ｢$[1, 2]
$(1, 2)
[1, 2]
｣,
    ｢my ($x, $m) = (1,2), True; say $x.raku; say $x.Array.raku; say Array($x).raku; my Array(Any) $z = $x; say $z.raku｣
        => ｢$(1, 2)
[1, 2]
[1, 2]
$[1, 2]
｣,
    ｢multi trait_mod:<is>(Routine $r, :$times!) { $r.wrap(-> |c { $times * callsame }) }; sub d($x) is times(2) { $x }; say d(3); say &d(3)｣
        => ｢6
6
｣,
    ｢multi trait_mod:<is>(Routine $r, :$times!) { $r.wrap(-> |c { $times * callsame }) }; sub d($x) is times(2) is times(5) { $x }; say d(3); say &d(3)｣
        => ｢30
30
｣,
    ｢multi trait_mod:<is>(Method $r, :$times!) { $r.wrap(-> |c { $times * callsame }) }; class T { method w($x) is times(4) { $x } }; class K is T { }; say T.w(3); say K.w(3)｣
        => ｢12
12
｣,
    ｢role Box[::T] { }; class IB does Box[Int] { }; say IB ~~ Box[Int]; say IB ~~ Box[Str]; say IB !~~ Box[Str]｣
        => ｢True
False
True
｣,
    ｢role Box[::T] { has T $.v }; class IB does Box[Int] { }; class SB does Box[Str] { }; say IB ~~ Box[Str]; say IB.new ~~ Box[Str]; say IB.does(Box[Str])｣
        => ｢False
False
False
｣,
    ｢role Box[::T] { method kind { T } }; class IB does Box[Int] { }; say IB ~~ Box[Str], IB !~~ Box[Str]｣
        => ｢FalseTrue
｣,
    ｢my Hash[Num:D, Str:D] $x .= new; say $x ~~ Hash[Num:D, Str:D]; say $x.isa(Hash[Num:D, Str:D]); say $x.WHAT === Hash[Num:D, Str:D]｣
        => ｢True
True
True
｣,
    ｢say Hash[Num:D, Str:D].raku; say Hash[Num:D, Str:D].^name; say Hash[Num, Str].new.WHAT.raku; say Hash[Num, Str].new.WHAT === Hash[Num,Str]｣
        => ｢Hash[Num:D,Str:D]
Hash[Num:D,Str:D]
Hash[Num,Str]
True
｣,
    ｢role S[::TV, ::TK] { has %.h is Hash[TV, TK] }; class D does S[Num, Str] {}; say D.new.h.isa(Hash[Num, Str]); say D.new.h.WHAT.raku; say D.new.h.WHAT === Hash[Num,Str]｣
        => ｢True
Hash[Num,Str]
True
｣,
    ｢my %h is Hash[Num:D, Str:D]; say %h.isa(Hash[Num:D, Str:D]); say %h.WHAT.raku｣
        => ｢True
Hash[Num:D,Str:D]
｣,
    ｢my %m is Map = a => 1; %m<b> = 2｣
        => ｢Cannot add key 'b' to an immutable Map
  in block <unit> at -e line 1

｣,
    ｢my %m := Map.new((a => 1)); %m<b> = 2｣
        => ｢Cannot add key 'b' to an immutable Map
  in block <unit> at -e line 1

｣,
    ｢my %m := Map.new((a => 1)); %m<a> = 2｣
        => ｢Cannot change key 'a' in an immutable Map
  in block <unit> at -e line 1

｣,
    ｢constant %k = Map.new((a => 1)); %k<a> = 2｣
        => ｢Cannot change key 'a' in an immutable Map
  in block <unit> at -e line 1

｣,
    ｢constant %k = Map.new((a => 1)); %k<b>:delete｣
        => ｢Can not remove values from a Map
  in block <unit> at -e line 1

｣,
    ｢constant %k = Map.new((a => 1)); %k<b>++｣
        => ｢Cannot resolve caller postfix:<++>(Nil:U); the following candidates
match the type but require mutable arguments:
    (Mu:U $a is rw)
    (int $a is rw --> int)
    (uint $a is rw --> uint)
    (num $a is rw --> num)

The following do not match for other reasons:
    (Bool:D $a is rw)
    (Bool:U $a is rw --> Bool::False)
    (Int:D $a is rw --> Int:D)
    (Mu:D $a is rw)
    (Num:D $a is rw)
    (Num:U $a is rw --> 0e0)
  in block <unit> at -e line 1

｣,
    ｢constant %k = Map.new((a => 1)); %k<b><c> = 1｣
        => ｢Cannot modify an immutable Nil value
  in block <unit> at -e line 1

｣,
    ｢constant k = Map.new((a => 1)); k<b> = 2｣
        => ｢Cannot add key 'b' to an immutable Map
  in block <unit> at -e line 1

｣,
    ｢constant $k = Map.new((a => 1)); $k<b> = 2｣
        => ｢Cannot add key 'b' to an immutable Map
  in block <unit> at -e line 1

｣,
    ｢constant @k = 1,2; @k[0] = 5｣
        => ｢Cannot modify an immutable List ((1 2))
  in block <unit> at -e line 1

｣,
    ｢constant @k = 1,2; @k[5] = 5｣
        => ｢Cannot modify an immutable List ((1 2))
  in block <unit> at -e line 1

｣,
    ｢constant %k = %(a => 1); %k<b> = 2; say %k｣
        => ｢{a => 1, b => 2}
｣,
    ｢multi trait_mod:<is>(Routine $r, :$times!) { $r.wrap(-> |c { $times * callsame }) }; multi trait_mod:<is>(Routine $r, :$desc!) { $r does role { method d { $desc } } }; sub d($x) is desc('both') is times(3) { $x }; say d(3); say &d(3); say &d.d｣
        => ｢9
9
both
｣,
    ｢multi trait_mod:<is>(Routine $r, :$times!) { $r.wrap(-> |c { $times * callsame }) }; multi trait_mod:<is>(Routine $r, :$desc!) { $r does role { method d { $desc } } }; sub d($x) is times(3) is desc('both')  { $x }; say d(3); say &d(3); say &d.d｣
        => ｢9
9
both
｣,
    ｢sub f { (try { return 5 }); $!.defined.say; 6 }; say f｣
        => ｢5
｣,
    ｢my $r = try { return 5; 1 }; say $r.defined, $!.defined; say $!.message｣
        => ｢FalseTrue
Attempt to return outside of any Routine
｣,
    ｢my $c = { my $r = try { return 5; 1 }; !$r.defined && $!.defined }; say $c()｣
        => ｢True
｣,
    ｢sub law(&c) { say c(1) }; law -> $ { my $r = try { return 1; 1 }; !$r.defined && $!.defined }｣
        => ｢True
｣,
    ｢my $o; sub s { sub t { fail 1 }; t(); CATCH { default { $o = 5 } } }; s(); say $o｣
        => ｢5
｣,
    ｢my $o; EVAL 'die 1; CATCH { default { $o = 5 } }'; say $o｣
        => ｢5
｣,
    ｢sub f(&c) {
  c()
}
sub g {
  f {
    EVAL q[

die 'x']
  }
}
g｣
        => ｢x
  in block  at -e line 3
  in sub f at -e line 2
  in sub g at -e line 5
  in block <unit> at -e line 11

｣,
    ｢sub f(&c) { c() }
EVAL q[f {
  die 'y' }]｣
        => ｢y
  in block <unit> at EVAL_0 line 2
  in block <unit> at -e line 2

｣,
    ｢sub f(&c) { c() }
f { EVAL q[die 5] }｣
        => ｢5
  in block  at -e line 1
  in sub f at -e line 1
  in block <unit> at -e line 2

｣,
    ｢sub h { EVAL q[

EVAL q{
 die 3}] }
h｣
        => ｢3
  in block <unit> at EVAL_0 line 2
  in sub h at -e line 1
  in block <unit> at -e line 5

｣,
;

plan +@rows;

for @rows {
    my $proc = run $*EXECUTABLE, '-e', .key, :merge;
    is $proc.out.slurp(:close), .value, .key;
}
