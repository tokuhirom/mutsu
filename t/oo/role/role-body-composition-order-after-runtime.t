use Test;

# #20001: a class composing a role after a run-time statement is composed at
# BEGIN time with the unit's other declarations, in source order, and the
# role's body runs once. A bare declaration's static half (`my $o;` split off
# `my $o = ...`) is not code, so it no longer shells the later class ahead of
# the earlier ones.
plan 5;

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

# A role's `proto method` trait runs once, when the role declares it, not
# again for each class that composes the role.
multi sub trait_mod:<is>(Method:D \meth, :$tagged!) {
    @GLOBAL::traits.push: $*PACKAGE.^name ~ ":" ~ meth.name;
}
role RT {
    proto method pt(|) is tagged {*}
    multi method pt(Str) { 1 }
}
class T does RT { }
is @GLOBAL::traits.join(","), "RT:pt", 'a role proto method trait runs once';
