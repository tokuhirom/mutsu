use Test;

# An exception thrown by a subset's `where` predicate propagates out of the
# type check instead of reading as "does not match" (#20982), as in rakudo:
# parameter binding, multi dispatch, smartmatch and scalar assignment.

plan 12;

my subset Dies where { die "dies-msg" };
my subset Fails where { fail "fails-msg" };
my subset Color where { $_ eq "red" || die "Value ($_) must be a valid color" };

# Parameter binding (`die`, and `fail` in the block body).
sub takes-dies(Dies $x) { }
sub takes-fails(Fails $x) { }
throws-like { takes-dies(1) }, Exception, message => 'dies-msg', 'binding: die propagates';
throws-like { takes-fails(1) }, Exception, message => 'fails-msg', 'binding: fail propagates';

# Multi dispatch: positional and named candidates.
multi sub paint(Color $fg) { "pos" }
multi sub paint(Color :$fg) { "named" }
throws-like { paint(:fg<blue>) }, Exception, message => /'valid color'/,
    'multi dispatch: the where exception, not "Cannot resolve caller"';
is paint(:fg<red>), 'named', 'multi dispatch still matches an accepted value';
throws-like { paint("blue") }, Exception, message => /'valid color'/,
    'multi dispatch: positional candidate';

# A method's parameter.
class C { method m(Dies $x) { } }
throws-like { C.m(1) }, Exception, message => 'dies-msg', 'method parameter';

# Smartmatch.
throws-like { 1 ~~ Dies }, Exception, message => 'dies-msg', 'smartmatch';
ok "red" ~~ Color, 'smartmatch still matches an accepted value';

# Assignment to a typed scalar.
my Color $c = "red";
throws-like { $c = "blue" }, Exception, message => /'valid color'/, 'assignment';
is $c, 'red', 'the failed assignment left the value';

# A predicate that returns a Failure (rather than throwing) is just false.
my subset Ret where sub ($x) { fail "returned" };
nok 1 ~~ Ret, 'a returned Failure is a non-match';
throws-like { my Ret $r = 1 }, X::TypeCheck::Assignment,
    'a returned Failure gives the ordinary type-check error';
