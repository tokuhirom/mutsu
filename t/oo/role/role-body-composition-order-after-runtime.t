use Test;

# #20001: a class composing a role after a run-time statement is composed at
# BEGIN time with the unit's other declarations, in source order, and the
# role's body runs once. A bare declaration's static half (`my $o;` split off
# `my $o = ...`) is not code, so it no longer shells the later class ahead of
# the earlier ones.
plan 4;

my @log;
BEGIN @log = ();
role RC { @log.push: "RC" }
class K does RC {}
my $o = 42;
role Outer { @log.push: "Outer" }
role Inner does Outer { @log.push: "Inner" }
class L does Inner {}
my $p;
role RP { @log.push: "RP" }
class M does RP {}

is @log.join(","), "RC,Inner,Outer,RP",
    'role bodies run once each, in declaration order';
ok L ~~ Outer, 'the composition still happened';
is $o, 42, 'the earlier initializer still ran';
nok $p.defined, 'a bare declaration still declares';
