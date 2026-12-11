use Test;

# A `BEGIN` in a role body names the role as `$?PACKAGE`, and a `BEGIN` in a
# class body that runs while the unit's prologue declares the class (a
# prologue effect comes before it) names the class, as rakudo does (#20998).
# A routine declared in a class body names the class too. The role tests
# come first, so their `BEGIN`s run at parse time: a role the parse does not
# compose keeps every later `BEGIN` in the prologue
# (t/oo/role/role-body-begin-runs-once-at-declaration.t covers that path).

plan 7;

my @nested;
class A {
    role N[$x] {
        BEGIN @nested.push: $?PACKAGE.^name;
        my class C { BEGIN @nested.push: $?PACKAGE.^name }
    }
    BEGIN @nested.push: $?PACKAGE.^name;
}
is-deeply @nested, ['A::N', 'A::N::C', 'A'], 'a role nested in a class, and a class in the role';

my $param;
role S[$a] { BEGIN $param = $?PACKAGE.^name }
is $param, 'S', 'a parametric role body BEGIN names the role';

role R { method r { } }
my @seen;
class G { BEGIN @seen.push: $?PACKAGE.^name }
class H { method x { }; BEGIN @seen.push: $?PACKAGE.^name }
is-deeply @seen, ['G', 'H'], 'class body BEGINs the prologue runs';

my $evaled = EVAL q[role Y { BEGIN $*OUT.print: '' }; my $n; class Z { BEGIN $n = $?PACKAGE.^name }; $n];
is $evaled, 'Z', 'an EVAL unit class body BEGIN names its class';

class K does R {
    sub f { $?PACKAGE.^name }
    method g { f() }
}
is K.g, 'K', 'a sub declared in a class body names the class';

class L {
    my $name = $?PACKAGE.^name;
    method name { $name }
}
is L.name, 'L', 'a class body statement names the class';

my $top;
BEGIN $top = $?PACKAGE.^name;
is $top, 'GLOBAL', 'a top-level BEGIN still names GLOBAL';
