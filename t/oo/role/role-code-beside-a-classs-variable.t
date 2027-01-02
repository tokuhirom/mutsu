use Test;
# Code of a role means the variables around the role, in an EVAL, a token and a
# signature too, not those of the class that composes it.

plan 38;

is-deeply do { my $v = 1; my role R { method m { EVAL q{$v++} } }; my class C does R { my $v = 50; method c { $v } }; C.m; (C.c, $v) }, (50, 2), 'EVAL in a method';
is-deeply do { my $v = 1; my role R { method m { (1,2).map({ EVAL q{$v++} }).eager } }; my class C does R { my $v = 50; method c { $v } }; C.m; (C.c, $v) }, (50, 3), 'EVAL in a block of a method';
is-deeply do { my $v = 1; my role R { my sub f { EVAL q{$v++} }; method m { f } }; my class C does R { my $v = 50; method c { $v } }; C.m; (C.c, $v) }, (50, 2), 'EVAL in a sub of the role';
is-deeply do { my $v = 1; my role R { method m { $::('v') } }; my class C does R { my $v = 50 }; C.m }, 1, 'a symbolic lookup';
is-deeply do { my $v = 1; my role R { method m { ::(q{$v}) } }; my class C does R { my $v = 50 }; C.m }, 1, 'a symbolic lookup with the sigil in the name';
is-deeply do { my $v = 1; my role R { has $.a = EVAL q{$v} }; my class C does R { my $v = 50 }; C.new.a }, 1, 'EVAL in the default of an attribute';
is-deeply do { my $v = 1; my role R { token t { a { $v++ } } }; my grammar G does R { my $v = 50; token TOP { <t> }; method c { $v } }; G.parse("a"); (G.c, $v) }, (50, 2), 'code of a token';
is-deeply do { my $v = 1; my role R { token t { $v } }; my grammar G does R { my $v = 50; token TOP { <t> } }; (G.parse("1").so, G.parse("50").so) }, (True, False), 'a scalar that a token interpolates';
is-deeply do { my @v = 1; my role R { token t { @v } }; my grammar G does R { my @v = 50; token TOP { <t> } }; (G.parse("1").so, G.parse("50").so) }, (True, False), 'an array that a token interpolates';
is-deeply do { my grammar C { my $v = 2; my role R { token t { $v } }; our grammar G does R { my $v = 50; token TOP { <t> } } }; (C::G.parse("2").so, C::G.parse("50").so) }, (True, False), 'a variable of the package around the role';
is-deeply do { my $v = 1; my $seen; my role R { token t($x) { . { $seen = $x } }; token u { <t($v)> } }; my grammar G does R { my $v = 50; token TOP { <u> } }; G.parse("a"); $seen }, 1, 'an argument of a subrule call';
is-deeply do { my $v = 1; my $seen; my role R { token t($x) { . { $seen = $x } }; token u { <t($v + 1)> } }; my grammar G does R { my $v = 50; token TOP { <u> } }; G.parse("a"); $seen }, 2, 'an expression as the argument';
is-deeply do { my $v = 1; my $seen; my role R { token t($x = $v) { . { $seen = $x } } }; my grammar G does R { my $v = 50; token TOP { <t> } }; G.parse("a"); $seen }, 1, 'the default of a token parameter';
is-deeply do { my $v = 1; my role R { token t($x where { $v == 1 }) { . }; token u { <t(5)> } }; my grammar G does R { my $v = 50; token TOP { <u> } }; G.parse("a").so }, True, 'the where clause of a token parameter';
is-deeply do { my $v = 1; my $seen; my grammar P { token t($x) { . { $seen = $x } }; token u { <t($v)> } }; my grammar G is P { my $v = 50; token TOP { <u> } }; G.parse("a"); $seen }, 1, 'an argument in an inherited rule';
is-deeply do { my $v = 1; my $seen; my grammar P { token t($x = $v) { . { $seen = $x } } }; my grammar G is P { my $v = 50; token TOP { <t> } }; G.parse("a"); $seen }, 1, 'a default in an inherited rule';
is-deeply do { my $seen; sub f { my $v = 1; my grammar G { token t($x = $v) { . { $seen = $x } }; token TOP { <t> } }; G }; f().parse("a"); $seen }, 1, 'a default that reads a variable of the routine';
is-deeply do { my role R { my $v = 7; method m { EVAL q{$v++}; $v } }; my class C does R { my $v = 50; method c { $v } }; (C.m, C.c) }, (8, 50), "the role's own variable";
is-deeply do { my role R { method m { EVAL q{self.x} } }; my class C does R { my $v = 50; method x { $v } }; C.m }, 50, "a method of the class reads the class's";

# The same as a program of its own.
is-deeply EVAL(q⟪my $v = 1; my role R { method m { EVAL q{$v++} } }; my class C does R { my $v = 50; method c { $v } }; C.m; (C.c, $v)⟫), (50, 2), "EVAL in a method, in an EVAL";
is-deeply EVAL(q⟪my $v = 1; my role R { method m { (1,2).map({ EVAL q{$v++} }).eager } }; my class C does R { my $v = 50; method c { $v } }; C.m; (C.c, $v)⟫), (50, 3), "EVAL in a block of a method, in an EVAL";
is-deeply EVAL(q⟪my $v = 1; my role R { my sub f { EVAL q{$v++} }; method m { f } }; my class C does R { my $v = 50; method c { $v } }; C.m; (C.c, $v)⟫), (50, 2), "EVAL in a sub of the role, in an EVAL";
is-deeply EVAL(q⟪my $v = 1; my role R { method m { $::('v') } }; my class C does R { my $v = 50 }; C.m⟫), 1, "a symbolic lookup, in an EVAL";
is-deeply EVAL(q⟪my $v = 1; my role R { method m { ::(q{$v}) } }; my class C does R { my $v = 50 }; C.m⟫), 1, "a symbolic lookup with the sigil in the name, in an EVAL";
is-deeply EVAL(q⟪my $v = 1; my role R { has $.a = EVAL q{$v} }; my class C does R { my $v = 50 }; C.new.a⟫), 1, "EVAL in the default of an attribute, in an EVAL";
is-deeply EVAL(q⟪my $v = 1; my role R { token t { a { $v++ } } }; my grammar G does R { my $v = 50; token TOP { <t> }; method c { $v } }; G.parse("a"); (G.c, $v)⟫), (50, 2), "code of a token, in an EVAL";
is-deeply EVAL(q⟪my $v = 1; my role R { token t { $v } }; my grammar G does R { my $v = 50; token TOP { <t> } }; (G.parse("1").so, G.parse("50").so)⟫), (True, False), "a scalar that a token interpolates, in an EVAL";
is-deeply EVAL(q⟪my @v = 1; my role R { token t { @v } }; my grammar G does R { my @v = 50; token TOP { <t> } }; (G.parse("1").so, G.parse("50").so)⟫), (True, False), "an array that a token interpolates, in an EVAL";
is-deeply EVAL(q⟪my grammar C { my $v = 2; my role R { token t { $v } }; our grammar G does R { my $v = 50; token TOP { <t> } } }; (C::G.parse("2").so, C::G.parse("50").so)⟫), (True, False), "a variable of the package around the role, in an EVAL";
is-deeply EVAL(q⟪my $v = 1; my $seen; my role R { token t($x) { . { $seen = $x } }; token u { <t($v)> } }; my grammar G does R { my $v = 50; token TOP { <u> } }; G.parse("a"); $seen⟫), 1, "an argument of a subrule call, in an EVAL";
is-deeply EVAL(q⟪my $v = 1; my $seen; my role R { token t($x) { . { $seen = $x } }; token u { <t($v + 1)> } }; my grammar G does R { my $v = 50; token TOP { <u> } }; G.parse("a"); $seen⟫), 2, "an expression as the argument, in an EVAL";
is-deeply EVAL(q⟪my $v = 1; my $seen; my role R { token t($x = $v) { . { $seen = $x } } }; my grammar G does R { my $v = 50; token TOP { <t> } }; G.parse("a"); $seen⟫), 1, "the default of a token parameter, in an EVAL";
is-deeply EVAL(q⟪my $v = 1; my role R { token t($x where { $v == 1 }) { . }; token u { <t(5)> } }; my grammar G does R { my $v = 50; token TOP { <u> } }; G.parse("a").so⟫), True, "the where clause of a token parameter, in an EVAL";
is-deeply EVAL(q⟪my $v = 1; my $seen; my grammar P { token t($x) { . { $seen = $x } }; token u { <t($v)> } }; my grammar G is P { my $v = 50; token TOP { <u> } }; G.parse("a"); $seen⟫), 1, "an argument in an inherited rule, in an EVAL";
is-deeply EVAL(q⟪my $v = 1; my $seen; my grammar P { token t($x = $v) { . { $seen = $x } } }; my grammar G is P { my $v = 50; token TOP { <t> } }; G.parse("a"); $seen⟫), 1, "a default in an inherited rule, in an EVAL";
is-deeply EVAL(q⟪my $seen; sub f { my $v = 1; my grammar G { token t($x = $v) { . { $seen = $x } }; token TOP { <t> } }; G }; f().parse("a"); $seen⟫), 1, "a default that reads a variable of the routine, in an EVAL";
is-deeply EVAL(q⟪my role R { my $v = 7; method m { EVAL q{$v++}; $v } }; my class C does R { my $v = 50; method c { $v } }; (C.m, C.c)⟫), (8, 50), "the role's own variable, in an EVAL";
is-deeply EVAL(q⟪my role R { method m { EVAL q{self.x} } }; my class C does R { my $v = 50; method x { $v } }; C.m⟫), 50, "a method of the class reads the class's, in an EVAL";
