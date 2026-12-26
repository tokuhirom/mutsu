use Test;

# `Deprecation.report` names the class or role a method is written in as the
# program spells it.

plan 4;

{ my class C { method m is DEPRECATED("x") { 1 } }; C.m }
{ my class C { method m is DEPRECATED("x") { 1 } }; C.m }
my $report = Deprecation.report;
is $report.lines[2], 'Method m (from C) seen at:', 'a lexical class';
is $report.comb('(from C)').elems, 1, 'two classes of one name are one entry';

role R { method m is DEPRECATED("x") { 1 } }
class D does R {}
D.m;
is Deprecation.report.lines[2], 'Method m (from R) seen at:', 'a role';
D.new.m;
is Deprecation.report.lines[2], 'Method m (from R) seen at:', 'a role, by an instance';
