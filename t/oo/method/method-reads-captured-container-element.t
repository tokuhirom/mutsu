use Test;

# A method that reads an element of an enclosing `@`/`%` lexical, assigned
# after the class was declared. The element read is fused with the captured
# variable's read (`IndexUpvalue` / `KeyUpvalue`), and a method body's capture
# analysis has to see the variable through the fused op too; it used to lose
# the capture and read `Nil` (#19975). Expected values are rakudo 2026.11's.

plan 4;

my @list;
my %map;
class Reader {
    method elem { @list[1] }
    method key  { %map<b> }
    method var-key($k) { %map{$k} }
}
@list = 10, 20, 30;
%map = a => 1, b => 2;

is Reader.elem, 20, 'a method reads an element of a captured array';
is Reader.key, 2, 'a method reads a literal key of a captured hash';
is Reader.var-key('a'), 1, 'and a key from a parameter';
%map<b> = 22;
is Reader.key, 22, 'and sees a later store';
