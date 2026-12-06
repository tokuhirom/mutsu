use v6;
use Test;

plan 6;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    (exitcode => $proc.exitcode, out => $proc.out.slurp(:close), err => $proc.err.slurp(:close))
}

my %parsed = run-code 'role Early { method n { 1 } }; BEGIN { say Early.^name }; 1 +;';
is %parsed<out>, "Early\n", 'a BEGIN sees a role before a later syntax error';

my %methods = run-code 'role HasMethod { method first { 1 } }; BEGIN { say HasMethod.^methods.elems }; 1 +;';
is %methods<out>, "1\n", 'a BEGIN sees a role method before a later syntax error';

my $value = 5;
role Captured { method get { $value } }
$value = 7;
class UsesCaptured does Captured { }
is UsesCaptured.new.get, 7, 'role methods capture the unit frame';

role Multi {
    multi method m(Int $x) { 'int' }
    multi method m(Str $x) { 'str' }
}
class UsesMulti does Multi { }
is UsesMulti.new.m('x'), 'str', 'role multi candidates keep their unit bodies';

role Group[Int $n] { method kind { 'param' } }
role Group { method kind { 'plain' } }
class Plain does Group { }
class Param does Group[2] { }
is Plain.new.kind, 'plain', 'the plain candidate retains its method';
is Param.new.kind, 'param', 'the parametric candidate keeps its own registration';
