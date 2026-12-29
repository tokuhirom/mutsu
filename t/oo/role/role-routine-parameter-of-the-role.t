use Test;
use MONKEY-SEE-NO-EVAL;

# `::?ROLE` and `::?CLASS` in the signatures of routines of a role body.
# Each program is run by EVAL; its output, or the first line of its error, is compared.

plan 12;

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

shows Q:to/CODE/, "(x x D)\n";
    my role R { multi sub u(::?ROLE:D $n) { "D" }; multi sub u($n) { "x" }; method go { u(Any), u(5), u(self) } }; say R.new.go
    CODE

shows Q:to/CODE/, "ERR Type check failed in binding to parameter '\$n'; expected T but got Int (5)";
    my role R { sub u(::?CLASS $n) { "D" }; method go { u(5) } }; my class T does R { }; say T.new.go
    CODE

shows Q:to/CODE/, "ERR Type check failed for return value; expected R but got Int (5)";
    my role R { sub u(--> ::?ROLE) { 5 }; method go { u() } }; my class T does R { }; say T.new.go
    CODE

shows Q:to/CODE/, "ERR Type check failed in binding to parameter '\$x'; expected R but got Int (5)";
    my role R { method go { my $c = -> ::?ROLE $x { 1 }; $c(5) } }; my class T does R { }; say T.new.go
    CODE

shows Q:to/CODE/, "ERR Type check failed in binding to parameter '\@n'; expected Positional[R] but got Array ([1]). You have to pass an";
    my role R { sub u(::?ROLE @n) { "D" }; method go { u([1]) } }; my class T does R { }; say T.new.go
    CODE

shows Q:to/CODE/, "ERR Type check failed in binding to parameter '\$n'; expected Array[R] but got Array ([1]). You have to pass an explicitly";
    my role R { sub u(Array[::?ROLE] $n) { "D" }; method go { u([1]) } }; my class T does R { }; say T.new.go
    CODE

shows Q:to/CODE/, "(x x D)\n";
    my role R[::T] { multi sub u(::?ROLE:D $n) { "D" }; multi sub u($n) { "x" }; method go { u(Any), u(5), u(self) } }; my class C does R[Int] { }; say C.new.go
    CODE

shows Q:to/CODE/, "ERR Type check failed in binding to parameter '\$x'; expected R but got Int (5)";
    my class R { method go { my $c = -> ::?CLASS $x { 1 }; $c(5) } }; say R.new.go
    CODE

shows Q:to/CODE/, "(x D)\n";
    my role R { proto u($) {*}; multi u(::?ROLE:D $n) { "D" }; multi u(Int $n) { "x" }; method go { u(5), u(self) } }; my class T does R { }; say T.new.go
    CODE

shows Q:to/CODE/, "ERR Type check failed in binding to parameter '\$n'; expected R but got Int (5)";
    my role R { method go { sub u(::?ROLE:D $n) { "D" }; u(5) } }; my class T does R { }; say T.new.go
    CODE

shows Q:to/CODE/, "ERR Type check failed in binding to parameter '\$n'; expected T but got Int (5)";
    my role R { method go { sub u(::?CLASS:D $n) { "D" }; u(5) } }; my class T does R { }; say T.new.go
    CODE

shows Q:to/CODE/, "ERR Type check failed in binding to parameter '\$x'; expected T but got Int (5)";
    my role R { method go { my sub f(::?CLASS:D $x) { 1 }; f(5) } }; my class T does R { }; say T.new.go
    CODE
