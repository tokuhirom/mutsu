use Test;
use MONKEY-SEE-NO-EVAL;

# Types declared in a routine of a role body.
# Each program is run by EVAL; its output, or the first line of its error, is compared.

plan 2;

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

shows Q:to/CODE/, "T::PI T::RI EE EE T::SS 3 bb True\nT::PI T::RI EE EE T::SS 3 bb True\n";
    my role T { my $c = 5; sub hh { $c }; method h { hh }; method it { my role RI { has $.k = 3 }; my class PI does RI { }; my enum EE <aa bb>; my subset SS of Int where 3; (PI.^name, RI.^name, EE.^name, aa.^name, SS.^name, PI.new.k, bb, 3 ~~ SS).join(" ") } }; my class K does T { }; say K.it; my class J does T { }; say J.it
    CODE

shows Q:to/CODE/, "T::QQ5\n";
    my role T { my $c = 5; sub hh { my class QQ { method z { QQ } }; QQ.new.z.^name ~ $c }; method h { hh } }; my class K does T { }; say K.h
    CODE
