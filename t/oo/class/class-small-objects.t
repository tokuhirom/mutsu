use Test;
use MONKEY-SEE-NO-EVAL;

# Objects of small classes: role puns, subclasses of core classes
# Each program is run by EVAL; its output, or the first line of its error, is compared.

plan 79;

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

shows Q«my role A { }; say A.new.^ver»,
    "6.d\n";
shows Q«my role A { }; say A.^ver»,
    "(Mu)\n";
shows Q«my role A { }; say A.new.^auth.raku, A.new.^api.raku»,
    "\"\"\"\"\n";
shows Q«my role A:ver<1.2>:auth<me> { }; say A.new.^ver, A.new.^auth»,
    "6.d\n";
shows Q«my role A[::T] { }; say A[Int].new.^ver»,
    "6.d\n";
shows Q«my class A { has $.a }; A.a(1)»,
    "ERR Too many positionals passed; expected 1 argument but got 2";
shows Q«my class A { has $.a }; A.a»,
    "ERR Cannot look up attributes in a A type object. Did you forget a '.new'?";
shows Q«my class A { has $.a }; A.new.a(1)»,
    "ERR Too many positionals passed; expected 1 argument but got 2";
shows Q«my class A { has $.a }; A.new.a(1, 2)»,
    "ERR Too many positionals passed; expected 1 argument but got 3";
shows Q«my class A { has $.a }; A.new.a(:b)»,
    "";
shows Q«my class A { has @.a }; A.a(1)»,
    "ERR Too many positionals passed; expected 1 argument but got 2";
shows Q«my class A { has $.a is rw }; A.a(1)»,
    "ERR Too many positionals passed; expected 1 argument but got 2";
shows Q«my class A { has $.a }; say (try A.a(1)); say $!.^name»,
    "Nil\nX::AdHoc\n";
shows Q«my class A { }; A.^parameterize(Int)»,
    "ERR No such method 'parameterize' for invocant of type";
shows Q«my class A { }; A.^enum_value_list»,
    "ERR No such method 'enum_value_list' for invocant of type";
shows Q«my role R { }; R.^enum_value_list»,
    "ERR No such method 'enum_value_list' for invocant of type";
shows Q«my class A is Int { }; A.new(5)<a>»,
    "ERR Type A does not support associative indexing.";
shows Q«my class A is Str { }; A.new(:value<x>)<a>»,
    "ERR Type A does not support associative indexing.";
shows Q«my class A is Num { }; A.new(5e0)<a>»,
    "ERR Type A does not support associative indexing.";
shows Q«my class A is Rat { }; A.new(1,2)<a>»,
    "ERR Type A does not support associative indexing.";
shows Q«my class A is Int { }; A.new(5){1}»,
    "ERR Type A does not support associative indexing.";
shows Q«my class A is Hash { }; say A.new[0].raku»,
    "\{}\n";
shows Q«my class A is Hash { }; say A.new[0].^name»,
    "A\n";
shows Q«my class A is Hash { }; my $a = A.new; $a<x> = 1; say $a[0]; say $a[0].WHICH eq $a.WHICH»,
    "\{x => 1}\nTrue\n";
shows Q«my class A is Hash { }; my $a = A.new; say $a[1]»,
    "ERR Index out of range. Is: 1, should be in 0..0";
shows Q«my class A is Map { }; say A.new((a => 1))[0]»,
    "A.new((a => 1))\n";
shows Q«my class A is Hash { }; my $a = A.new; $a[0] = 5; say $a»,
    "5\n";
shows Q«my role A { }; my $o = A; say $o.^mro»,
    "ERR No such method 'mro' for invocant of type";
shows Q«my role A { }; say A.^mro»,
    "ERR No such method 'mro' for invocant of type";
shows Q«my $x = X::AdHoc.new(payload => 1); say $x.clone(:payload(2)).payload»,
    "2\n";
shows Q«my $x = X::AdHoc.new(payload => 1); say $x.clone(:payload(2)).message»,
    "2\n";
shows Q«my $x = X::TypeCheck.new(got => 1, expected => Int, operation => "x"); say $x.clone(got => 5).got»,
    "1\n";
shows Q«my $x = X::AdHoc.new(payload => 1); my $y = $x.clone(:payload(2)); $y.throw»,
    "ERR 2";
shows Q«my class A is Hash { }; my $a = A.new; $a[1] = 5; say $a»,
    "ERR Index out of range. Is: 1, should be in 0..0";
shows Q«my class A is Hash { }; my $a = A.new; $a[0] = 5; say $a»,
    "5\n";
shows Q«my class A is Hash { }; my $a = A.new; say $a.AT-POS(0).^name; say $a.AT-POS(1).^name; say $a.EXISTS-POS(0)»,
    "A\nFailure\nTrue\n";
shows Q«my class A is Hash { }; my $a = A.new; say $a[0,1].raku»,
    "(\$\{}, Failure.new(exception => X::OutOfRange.new(what => \"Index\", got => 1, range => \"0..0\", comment => Any), backtrace => Backtrace.new))\n";
shows Q«my class A is Hash { }; my %a is A; say %a[0].^name»,
    "A\n";
shows Q«my class A is Hash { }; my %a is A; %a<x> = 3; %a[0] = 4; say %a»,
    "ERR Odd number of elements found where hash initializer expected:";
shows Q«my role R { }; R.new.^ver.say; say R.^pun.^ver; my class C does R {}; say C.new.^ver.raku»,
    "6.d\n6.d\nMu\n";
shows Q«my role A { has $.x = 3 }; A.x(1)»,
    "ERR Too many positionals passed; expected 1 argument but got 2";
shows Q«my class A { has $.x = 3 }; say A.x: 1»,
    "ERR Too many positionals passed; expected 1 argument but got 2";
shows Q«grammar G { has $.x }; say G.x(1)»,
    "ERR Too many positionals passed; expected 1 argument but got 2";
shows Q«my class A { has $.x }; my class B is A { }; B.x(1)»,
    "ERR Too many positionals passed; expected 1 argument but got 2";
shows Q«my class A { has $.x }; say A.?x(1)»,
    "ERR Too many positionals passed; expected 1 argument but got 2";
shows Q«my role A { }; say A.^mro»,
    "ERR No such method 'mro' for invocant of type";
shows Q«my class A { }; A.^parameterize(Int)»,
    "ERR No such method 'parameterize' for invocant of type";
shows Q«my class A { }; say A.HOW.parameterize(A, Int)»,
    "ERR No such method 'parameterize' for invocant of type";
shows Q«my class A is Num { }; A.new("a", 1)»,
    "ERR Default constructor for 'A' only takes named arguments";
shows Q«my $x = X::AdHoc.new(payload => 1); say $x.clone(:payload("q")).message, $x.message»,
    "q1\n";
shows Q«my $x = X::TypeCheck.new(got => 1, expected => Int, operation => "x"); say $x.clone(operation => "y").operation»,
    "y\n";
shows Q«my class X::Foo is X::TypeCheck { has $.z }; say X::Foo.new(z => 1).clone(z => 2, operation => 5).operation»,
    "5\n";
shows Q«my class A is Hash { }; my %a is A; %a<x> = 3; try { %a[0] = 4 }; say $!.^name; say %a»,
    "X::Hash::Store::OddNumber\n\{x => 3}\n";
shows Q«my class A is Hash { }; my %a is A; %a<x> = 3; %a[1] = 4; say %a»,
    "ERR Index out of range. Is: 1, should be in 0..0";
shows Q«my class A is Hash { }; my %a is A; %a[0] = (a => 5); say %a»,
    "\{a => 5}\n";
shows Q«my class A is Hash { }; my $a = A.new; $a<x> = 1; say $a[0]<x>»,
    "1\n";
shows Q«my class F is X::TypeCheck { }; my $f = F.new(operation => 5); say $f.operation»,
    "5\n";
shows Q«my class F is X::TypeCheck { }; say F.new(got => 1, expected => Str).expectedn»,
    "Str\n";
shows Q«my class A is Num { }; A.new("a", 1)»,
    "ERR Default constructor for 'A' only takes named arguments";
shows Q«my role A { }; say A.^pun.^ver»,
    "6.d\n";
shows Q«my role A { }; say A.^pun.^ver.WHAT»,
    "(Str)\n";
shows Q«my role A { }; say A.new.^ver»,
    "6.d\n";
shows Q«module M { our role A is export { } }; say M::A.new.^ver»,
    "6.d\n";
shows Q«{ my role A { }; say A.new.^ver }»,
    "6.d\n";
shows Q«my role A { method m { self.^ver } }; say A.m; say A.new.m»,
    "6.d\n6.d\n";
shows Q«my role A { }; my role A[::T] { }; say A.new.^ver, A[Int].new.^ver»,
    "6.d6.d\n";
shows Q«my class F is X::TypeCheck { }; say F.new(got => 1, expected => Str).gotn»,
    "Int (1)\n";
shows Q«my class F is X::TypeCheck { }; say F.new(got => 1, expected => Str).explain»,
    "expected Str but got Int (1)\n";
shows Q«my class F is X::TypeCheck { }; my class G is F { }; say G.new(got => "a", expected => Int).expectedn»,
    "Int\n";
shows Q«my class F is X::TypeCheck { }; say F.new(got => 1, expected => Str).priors.raku»,
    "\"\"\n";
shows Q«my class F is X::TypeCheck::Binding { }; say F.new(got => 1, expected => Str).operation»,
    "binding\n";
# What a class of the program declares comes before the accessors of a core
# exception class above it.
shows Q«my class E is X::TypeCheck { has $.got }; say E.new(got => 1).clone(got => 2).got»,
    "2\n";
shows Q«my class E is X::TypeCheck::Return { has $.expected }; say E.new(expected => 1).clone(expected => 2).expected»,
    "2\n";
shows Q«my class F is X::AdHoc { has $!payload = 7; method pp { $!payload } }; say F.new.clone(payload => 8).pp»,
    "7\n";
shows Q«my role G { has $.got }; my class E is X::TypeCheck does G { }; say E.new(got => 1).clone(got => 2).got»,
    "2\n";
# Index 0 of a Hash object is the variable, also once the object has a key.
shows Q«my class H is Hash { }; my $h = H.new; $h<a> = 1; $h[0] = 5; say $h»,
    "5\n";
shows Q«my class H is Hash { }; my $h = H.new; $h<a> = 1; $h[0] += 5; say $h»,
    "6\n";
shows Q«my class H is Hash { }; sub f { my $h = H.new; $h<a> = 1; $h[0] = 5; say $h }; f»,
    "5\n";
shows Q«my class H is Hash { }; my $h = H.new; $h<a> = 1; my $o = $h; my &g = { $h }; $h[0] = 5; say $h, $o, g»,
    "5\{a => 1}5\n";
