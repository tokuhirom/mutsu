use Test;
use MONKEY-SEE-NO-EVAL;

# Short type names in a mixin and in a parameterized type.
# Each program is run by EVAL; its output, or the first line of its error, is compared.

plan 3;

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

shows Q:to/CODE/, "(Attribute+\{It})\n(K+\{Lo})\nM::K+\{M::Lo}\n(K+\{Lo}+\{It})\nM::K+\{M::Lo}+\{M::It}.newM::K+\{M::Lo}+\{M::It}.new\n";
    my module M { our role It { }; my role Lo { } ; our class K { }; our sub f { say (Attribute but It).WHAT; say (K.new but Lo).WHAT; say (K.new but Lo).^name; my $x = K.new but Lo; $x does It; say $x.WHAT; dd $x; print $x.raku; say $x } }; M::f
    CODE

shows Q:to/CODE/, "(B+\{D})\n(B+\{D})\n(B+\{D})\n(Array[B])\n(B:D)\n(Array[B]+\{D})\n";
    my class A::B { }; my role C::D { }; say (A::B but C::D); say (A::B.new but C::D).WHAT.gist; say "{(A::B but C::D).gist}"; say Array[A::B].new.WHAT; say A::B:D; say (Array[A::B] but C::D)
    CODE

shows Q:to/CODE/, "(Array[B:D])\n(B(Int))\n(Array[B(Int)])\n(Array)\n(Array[B])\n(Hash[B])\n(Hash[Any,B])\n[]\n";
    my class A::B { }; say Array[A::B:D]; say A::B(Int); say Array[A::B(Int)]; say (A::B,).Array.WHAT; my A::B @a; say @a.WHAT; my A::B %h; say %h.WHAT; my %g{A::B}; say %g.WHAT; say (my A::B @)
    CODE
