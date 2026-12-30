use Test;
use MONKEY-SEE-NO-EVAL;

# nqp::clone_nd keeps the name of the container it copies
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

shows Q«use nqp; my class A { has Str $.bar is rw where * ~~ /a/ }; my $c := A.^attributes[0].auto_viv_container; my $d := nqp::clone_nd($c); try $d = "x"; say $!.message; my $i = A.new; A.^attributes[0].set_value($i, $d); $i.bar = "za"; try $i.bar = "no"; say $!.message»,
    "Type check failed in assignment to \$!bar; expected <anon> but got Str (\"x\")\nType check failed in assignment to \$!bar; expected <anon> but got Str (\"no\")\n";
shows Q«use nqp; my class A { has Str $.bar is rw }; my $c := A.^attributes[0].auto_viv_container; my $d := nqp::clone_nd($c); try $d = 3; say $!.message; my $i = A.new; A.^attributes[0].set_value($i, $d); $i.bar = "za"; try $i.bar = 3; say $!.message»,
    "Type check failed in assignment to \$!bar; expected Str but got Int (3)\nType check failed in assignment to \$!bar; expected Str but got Int (3)\n";
shows Q«use nqp; my class A { has Str:D $.bar is rw = "a" }; my $c := A.^attributes[0].auto_viv_container; my $d := nqp::clone_nd($c); try $d = 3; say $!.message; my $i = A.new; A.^attributes[0].set_value($i, $d); $i.bar = "za"; try $i.bar = Str; say $!.message»,
    "Type check failed in assignment to \$!bar; expected Str:D but got Int (3)\nType check failed in assignment to \$!bar; expected Str:D but got Str (Str) (perhaps Nil was assigned to a :D which had no default?)\n";
