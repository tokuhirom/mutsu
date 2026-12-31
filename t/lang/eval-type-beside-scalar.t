use Test;
use MONKEY-SEE-NO-EVAL;

# a type and a scalar of one name, in EVAL and in blocks
# Each program is run by EVAL; its output, or the first line of its error, is compared.

plan 27;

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

shows Q«my class Kind { method w { 'outer' } }; my $Kind = 'mine'; EVAL 'my class Kind { method w { "inner" } }; 1'; say Kind.w; say $Kind»,
    "outer\nmine\n";
shows Q«my class Kind { method w { 'outer' } }; EVAL 'my class Kind { method w { "inner" } }; 1'; say Kind.w»,
    "outer\n";
shows Q«my class Kind { method w { 'outer' } }; my $Kind = 'mine'; EVAL 'my $Kind = 5; 1'; say Kind.w; say $Kind»,
    "outer\nmine\n";
shows Q«my class Kind { method w { 'outer' } }; my $Kind = 'mine'; EVAL 'my $Kind = 5; my class Kind {}; 1'; say Kind.w; say $Kind»,
    "outer\nmine\n";
shows Q«my class Kind { method w { 'outer' } }; my $Kind = 'mine'; EVAL '$Kind = 5; my class Kind {}; 1'; say Kind.w; say $Kind»,
    "outer\n5\n";
shows Q«my $Kind = 'mine'; EVAL 'my class Kind { method w { "inner" } }; say Kind.w; 1'; say $Kind; say ::('Kind') ~~ Failure»,
    "inner\nmine\nTrue\n";
shows Q«my enum Kind <a b>; my $Kind = 'mine'; EVAL 'my enum Kind <c d>; 1'; say Kind::a; say Kind.^name; say $Kind»,
    "a\nKind\nmine\n";
shows Q«my role Kind { method w { 'outer' } }; my $Kind = 'mine'; EVAL 'my role Kind { method w { "inner" } }; 1'; say Kind.w; say $Kind»,
    "outer\nmine\n";
shows Q«my class Kind { method w { 'outer' } }; my $Kind = 'mine'; { my class Kind { method w { "inner" } }; say Kind.w }; say Kind.w; say $Kind»,
    "inner\nouter\nmine\n";
shows Q«my class Kind { method w { 'outer' } }; my $Kind = 'mine'; my sub f { EVAL 'my class Kind { method w { "inner" } }; Kind.w' }; say f(); say Kind.w; say $Kind»,
    "inner\nouter\nmine\n";
shows Q«my class Kind { method w { 'outer' } }; my sub f($Kind) { EVAL 'my class Kind { method w { "inner" } }; 1'; Kind.w ~ $Kind }; say f(3)»,
    "outer3\n";
shows Q«constant Kind = 7; my $Kind = 'mine'; EVAL 'my class Kind { method w { "inner" } }; 1'; say Kind; say $Kind»,
    "7\nmine\n";
shows Q«my class Kind { method w { 'outer' } }; my $Kind = 'mine'; EVAL 'my class Kind { method w { "inner" } }; 1' for 1..2; my $o = Kind.new; say $o.w; say $o ~~ Kind; my Kind $z = $o; say $z.w»,
    "outer\nTrue\nouter\n";
shows Q«my $A = 1; EVAL q[my $A = 5; 1]; say $A»,
    "1\n";
shows Q«EVAL q[my $A = 5; 1]; say EVAL q[my $x = try EVAL q<$A>; $x.raku]»,
    "Any\n";
shows Q«my sub f {my $Kind = "mine"; EVAL q[my $Kind = 5; 1]; say $Kind}; f»,
    "mine\n";
shows Q«my $Kind-Of = "mine"; EVAL q[my Int $Kind-Of = 5; $Kind-Of++; 1]; $Kind-Of ~= 's'; say $Kind-Of»,
    "mines\n";
shows Q«my $Kind = 1; { my class Kind {}; $Kind++ }; say $Kind»,
    "2\n";
shows Q«my $Kind = 1; { my class Kind {}; $Kind = 5 }; say $Kind»,
    "5\n";
shows Q«my $Kind = 1; { my role Kind {}; $Kind++ }; say $Kind»,
    "2\n";
shows Q«my sub f { my $Kind = 1; { my role Kind {}; $Kind++ }; say $Kind}; f»,
    "2\n";
shows Q«my $Kind = 1; { my enum Kind <a b>; $Kind = 3 }; say $Kind»,
    "3\n";
shows Q«my $Kind = 1; { my subset Kind of Int; $Kind = 3 }; say $Kind»,
    "3\n";
shows Q«my $Kind = 1; { { my class Kind {}; $Kind = 5 }; $Kind++ }; say $Kind»,
    "6\n";
shows Q«my class Kind { method w { 1 } }; my $Kind = 1; { my class Kind { method w { 2 } }; $Kind = Kind.w }; say $Kind, Kind.w»,
    "21\n";
shows Q«my $Kind = 1; my &f; { my class Kind { method w { 3 } }; &f = { $Kind++; Kind.w } }; say f(); say $Kind»,
    "3\n2\n";
shows Q«my $É = 1; EVAL q[my $É = 5; 1]; say $É»,
    "1\n";
