use lib $?FILE.IO.parent(2).add('lib').Str;
use Test;
use RoleBodyBesideFileVars;

# The body of a role runs when a class composes it. What the body declares is
# its own there, also beside a variable of that name in the module's file.

plan 13;

sub of-file { RoleBodyBesideFileVars::of-file() }

class A does Code { }
is A.m, 77, 'a method calls the code variable of the role';
is A.e, 77, 'and so does its EVAL';
is of-file(), '1010', 'the variable of the file keeps its code';

class B does Code { my &v = { 96 }; method c { v() } }
is B.m ~ B.e, '7777', 'beside one of the class';
is B.c, 96, 'the class has its own';

class C does CodeLater { }
is C.m, 77, 'a code variable assigned later';
class D does CodeBound { }
is D.m, 77, 'a bound one';
class E does ScalarLater { }
is E.m, 78, 'a scalar assigned later';
is of-file(), '1010', 'the variables of the file keep their values';

grammar F does Rule { }
my $*seen;
is F.new.q, 77, 'the default of an attribute';
F.parse('', :rule<t>);
is $*seen, 77, 'the code of a token';

class G does Plain { my $s = 5; my &v = { 6 } }
is G.m, '10-1010', 'a role that declares none means those of the file';
is (1 but Code).m, 77, 'a mixin';
