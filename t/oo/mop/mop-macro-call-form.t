use Test;

# The call form of the MOP macros (#20164): rakudo's setting declares each as
# `sub NAME(Mu \x) { x.NAME }`. A one-argument call is the method call; a
# routine the program declares, binds or imports takes the name instead; any
# other number of arguments can never bind. Checked against rakudo 2026.11.

plan 15;

is-deeply (DEFINITE(1), DEFINITE(Int)), (True, False), 'DEFINITE(x)';
is REPR(1), 'P6opaque', 'REPR(x)';
ok WHERE(1) ~~ Int, 'WHERE(x)';
is WHO(Int).^name, 'Stash', 'WHO(x)';
is WHICH(1), 1.WHICH, 'WHICH(x)';
class C { method WHICH { "custom" } }
is WHICH(C.new), 'custom', 'WHICH(x) reaches a class of its own';
is WHAT(1), Int, 'WHAT(x)';
is HOW(1).^name, 1.HOW.^name, 'HOW(x)';
is-deeply (1, Int).map({ DEFINITE $_ }).List, (True, False), 'the listop form';

throws-like 'WHAT()', X::TypeCheck::Argument,
    message => 'Calling WHAT() will never work with declared signature (Mu \x)';
throws-like 'DEFINITE(1, 2)', X::TypeCheck::Argument,
    message => 'Calling DEFINITE(Int, Int) will never work with declared signature (Mu \x)';

{
    sub DEFINITE($) { "mine" }
    is DEFINITE(1), 'mine', 'a routine of the name declared before the call wins';
}
{
    is DEFINITE(1), 'later', '... and one declared after it';
    sub DEFINITE($) { "later" }
}
{
    my &WHICH = -> $ { "bound" };
    is WHICH(1), 'bound', 'a &name binding wins';
}
is &WHAT(1), Int, '&WHAT is still callable';
