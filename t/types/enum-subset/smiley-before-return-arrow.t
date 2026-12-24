use Test;

# `:D-->` is the smiley `:D` and the arrow `-->`; a smiley's name goes on
# only when a letter follows the hyphen.
plan 4;

sub f(Int:D--> Bool) { True }
is f(3), True, 'a type smiley right before the return arrow';
is &f.returns, Bool, 'the return type is read';
class C { method m(C:D--> Int) { 4 } }
is C.new.m(C.new), 4, 'in a method signature';
throws-like 'sub g(Int:D-x $a) { }', Exception, 'a longer word is still refused';
