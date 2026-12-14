use Test;
use MONKEY-SEE-NO-EVAL;

# ADR-21148 stage 2: a builtin-typed scalar the code bakes writes no
# name-keyed type record. Every store that reaches it by name, or through a
# container that escaped its slot, is still checked against its type.

plan 15;

sub w($p is rw) { $p = "s" }
sub r(\p) { p = "s" }

{
    my Int $x = 1;
    throws-like { w($x) }, X::TypeCheck::Assignment, 'an is rw argument';
    throws-like { r($x) }, X::TypeCheck::Assignment, 'a raw argument';
    my $y := $x;
    throws-like { $y = "s" }, X::TypeCheck::Assignment, 'a := alias';
    is $x.VAR.of.^name, 'Int', '.VAR.of';
    throws-like { EVAL q[$x = "s"] }, X::TypeCheck::Assignment, 'EVAL';
    throws-like { ::('$x') = "s" }, X::TypeCheck::Assignment, 'a symbolic name';
    my &c = { $x = "s" };
    throws-like { c() }, X::TypeCheck::Assignment, 'a closure';
    is $x, 1, 'the variable keeps its value';
}

{
    my Str $s;
    is $s.^name, 'Str', 'an uninitialized declaration holds its type object';
    $s = "a";
    $s = Nil;
    is $s.^name, 'Str', 'Nil resets it to the type object';
}

{
    my int8 $n = 127;
    my &bump = { $n++ };
    bump();
    is $n, -128, 'a captured narrow native wraps';
}

for ^3 -> $i {
    my Int $k = $i;
    throws-like { $k = "s" }, X::TypeCheck::Assignment, "a loop body's declaration, iteration $i" if $i == 2;
    LAST { pass 'loop declarations' }
}

# A string snippet EVALed in the declaring frame's context assigns by name.
sub in-sub { my Int $z; throws-like q[$z = 'xyz'], X::TypeCheck::Assignment, 'a snippet in a sub frame' }
in-sub();
{
    my $b of Int;
    throws-like q[$b = 'xyz'], X::TypeCheck::Assignment, 'a snippet in a block, `of` spelling';
}
