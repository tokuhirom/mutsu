use Test;
use lib $?FILE.IO.parent(3).add('lib').Str;
use RoleBodySubsetAttribute;

# The default of a role's attribute reads the lexicals and types of the role
# body, also when the role was mixed in for the first time by a routine or an
# `EVAL` whose frame is gone (#24455).

plan 11;

class Plain { }
sub letter($x) { $x but RoleBodySubsetAttribute }

for 1, 2 -> $n {
    is EVAL('letter(Plain.new).T.gist'), '(Letter)', "a `my subset` of a module's role, mixed into an object, EVAL $n";
    is EVAL('letter({}).T.gist'), '(Letter)', "... into a hash, EVAL $n";
}

{
    my role R { my $q = 7; has $.n = $q; method inc { $q++ } }
    sub f($x) { $x but R }
    is EVAL('f(1).n'), 7, 'a variable of the body';
    is f(1).n, 7, '... after the EVAL';
    f(1).inc;
    is f(1).n, 8, '... which a method of the role writes';
}

{
    my role R { my class In { method a { 5 } }; has $.n = In.new }
    sub f($x) { $x but R }
    is EVAL('f(Plain.new).n.a'), 5, 'a class of the body';
    is f(Plain.new).n.a, 5, '... after the EVAL';
}

{
    my role R[$t] { my $q = $t ~ 'z'; has $.n = $q }
    sub f($t) { 1 but R[$t] }
    is EVAL('f("a").n'), 'az', 'a variable of a role with arguments';
    is f('a').n ~ f('b').n, 'azbz', '... one for each argument';
}
