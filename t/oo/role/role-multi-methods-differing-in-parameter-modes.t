use Test;
use MONKEY-SEE-NO-EVAL;

# Role multis whose parameters differ only in passing mode, return type or a named where clause.
# Each program is run by EVAL; its output, or the first line of its error, is compared.

plan 21;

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

shows Q:to/CODE/, "ERR Ambiguous call to 'p(S: Str)'; these signatures all match:";
    my role S { multi method p(Str $n) { 1 }; multi method p(Str $n is copy) { 2 } }; say S.p("a")
    CODE

shows Q:to/CODE/, "ERR Ambiguous call to 'p(S: Str)'; these signatures all match:";
    my role S { multi method p(Str $n is copy) { 1 }; multi method p(Str $n is raw) { 2 } }; say S.p("a")
    CODE

shows Q:to/CODE/, "2\n";
    my role S { multi method p(Str $n is rw) { 1 }; multi method p(Str $n is copy) { 2 } }; say S.p("a")
    CODE

shows Q:to/CODE/, "1\n2\n";
    my role S { multi method p(Str $n is rw) { 1 }; multi method p(Str $n) { 2 } }; my $x = "a"; say S.p($x); say S.p("b")
    CODE

shows Q:to/CODE/, "2\n1\n";
    my role S { multi method p(Str $n) { 1 }; multi method p(Str $n is rw) { 2 } }; my $x = "a"; say S.p($x); say S.p("b")
    CODE

shows Q:to/CODE/, "2\n";
    my role S { multi method p(Str :$n! is rw) { 1 }; multi method p(Str :$n! is copy) { 2 } }; say S.p(:n<a>)
    CODE

shows Q:to/CODE/, "ERR Ambiguous call to 'p(S: Str)'; these signatures all match:";
    my role S { multi method p(Str \n) { 1 }; multi method p(Str $n) { 2 } }; say S.p("a")
    CODE

shows Q:to/CODE/, "3\n1\n";
    my role S { multi method p($n is rw) { 1 }; multi method p($n) { 2 } }; my class T does S { multi method p($n) { 3 } }; say T.p("a"); my $v = 1; say T.p($v)
    CODE

shows Q:to/CODE/, "3\n1\n";
    my role S { multi method p($n is rw) { 1 } }; my class T does S { multi method p($n) { 3 } }; say T.p("a"); my $v = 1; say T.p($v)
    CODE

shows Q:to/CODE/, "1\n3\n";
    my role S { multi method p($n) { 1 } }; my class T does S { multi method p($n is rw) { 3 } }; say T.p("a"); my $v = 1; say T.p($v)
    CODE

shows Q:to/CODE/, "ERR Ambiguous call to 'p(S: Str)'; these signatures all match:";
    my role S { multi method p(Str $n --> Int) { 1 }; multi method p(Str $n) { 2 } }; say S.p("a")
    CODE

shows Q:to/CODE/, "2\n1\n";
    my role A { multi method p($n is rw) { 1 } }; my role B { multi method p($n) { 2 } }; my class T does A does B { }; say T.p("a"); my $v = 1; say T.p($v)
    CODE

shows Q:to/CODE/, "ERR Ambiguous call to 'p(T: Str)'; these signatures all match:";
    my role A { multi method p($n is copy) { 1 } }; my role B { multi method p($n) { 2 } }; my class T does A does B { }; say T.p("a")
    CODE

shows Q:to/CODE/, "1\n2\n";
    my role A { multi method p($n) { 1 } }; my role B does A { multi method p($n is rw) { 2 } }; my class T does B { }; say T.p("a"); my $v = 1; say T.p($v)
    CODE

shows Q:to/CODE/, "onetwo\n";
    my role Opt { multi method o(:$w! where { $_ == 1 }) { "one" }; multi method o(:$w! where { $_ == 2 }) { "two" } }; my class C does Opt { }; say C.o(:w(1)), C.o(:w(2))
    CODE

shows Q:to/CODE/, "onetwo\n";
    my role Opt { multi method o(Int:U :else($), :$w! where { $_ == 1 }) { "one" }; multi method o(Int:U :else($), :$w! where { $_ == 2 }) { "two" } }; my class C does Opt { }; say C.o(:w(1)), C.o(:w(2))
    CODE

shows Q:to/CODE/, "onetwo\n";
    my role Opt { multi method o(:else($), :$w! where { $_ == 1 }) { "one" }; multi method o(:else($), :$w! where { $_ == 2 }) { "two" } }; my class C does Opt { }; say C.o(:w(1)), C.o(:w(2))
    CODE

shows Q:to/CODE/, "two\n";
    my role Opt { multi method o(Int :%w! where { .elems == 1 }) { "one" }; multi method o(Int :%w! where { .elems == 2 }) { "two" } }; my class C does Opt { }; my Int %w = a => 1, b => 2; say C.o(:%w)
    CODE

shows Q:to/CODE/, "role1class\n";
    my role Opt { multi method o(:$w where 1) { "role1" }; multi method o(:$w where 2) { "role2" } }; my class C does Opt { multi method o(:$w where 2) { "class" } }; say C.o(:w(1)), C.o(:w(2))
    CODE

shows Q:to/CODE/, "role1class\n";
    my role Opt { multi method o(:$w! where 1) { "role1" } }; my class C does Opt { multi method o(:$w! where 2) { "class" } }; say C.o(:w(1)), C.o(:w(2))
    CODE

shows Q:to/CODE/, "ab\n";
    my role A { multi method o(:$w! where 1) { "a" } }; my role B { multi method o(:$w! where 2) { "b" } }; my class C does A does B { }; say C.o(:w(1)), C.o(:w(2))
    CODE
