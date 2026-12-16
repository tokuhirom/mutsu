use Test;

# ADR-22082: an identifier, modifier-free, argument-less `.WHAT`, `.HOW`,
# `.WHO`, `.WHERE`, `.VAR`, `.REPR` and `.DEFINITE` is a MOP macro, not a
# method call. Every other form of the call is ordinary dispatch.

plan 41;

class C { method WHAT { 'mine' } }

# The plain call never reaches a user method; the other forms do.
is C.new.WHAT.^name, 'C', 'plain .WHAT ignores a user method WHAT';
is C.new."WHAT"(), 'mine', 'quoted .WHAT calls the user method';
my $n = 'WHAT';
is C.new."$n"(), 'mine', 'a dynamic name calls the user method';
is (C.new,)».WHAT, ('mine',), 'a hyper call calls the user method';
is C.new.C::WHAT, 'mine', '.C::WHAT calls the user method';
is C.new.Mu::WHAT.^name, 'C', ".Mu::WHAT runs Mu's method on the receiver";
is 5.^find_method('WHAT')(5).^name, 'Int', '.^find_method finds Mu.WHAT';

class E { method WHAT { 'e:' ~ callsame.^name } }
is E.new."WHAT"(), 'e:E', "callsame reaches Mu's WHAT";

class D { method DEFINITE { 'd' } }
is D.new."DEFINITE"(), 'd', 'quoted .DEFINITE calls the user method';
ok D.new.DEFINITE === True, 'plain .DEFINITE is the macro';

# A macro neither autothreads nor consults the junction.
is any(1, 2).WHAT.^name, 'Junction', 'plain .WHAT of a junction';
is any(1, 2)."WHAT"().^name, 'Junction', 'quoted .WHAT of a junction';
is (1, 2)».WHAT.map(*.^name), <Int Int>, 'hyper .WHAT describes each element';

# Mu answers all seven names.
ok Mu.^can($_), "Mu can $_" for <WHAT HOW WHO WHERE VAR REPR DEFINITE>;

# .VAR decides at run time whether its operand is a container.
my $x = 1;
my @a = 1, 2;
sub g is rw { $x }
sub f { my $y = 1; $y }
class P { has $.a is rw; method m { self.a.VAR.^name } }
is g().VAR.^name, 'Scalar', '.VAR of an is rw routine call';
is f().VAR.^name, 'Int', '.VAR of a plain routine call';
is @a.head.VAR.^name, 'Scalar', '.VAR of a container-returning method call';
is P.new(a => 1).m, 'Scalar', '.VAR of an is rw accessor';
my Int $t;
is $t.VAR.of.^name, 'Int', ".VAR keeps the variable's descriptor";

# A Proxy: .WHAT describes the FETCHed value, .VAR is the Proxy.
my $p := Proxy.new(FETCH => { 42 }, STORE => -> $, $ { });
is $p.WHAT.^name, 'Int', '.WHAT of a Proxy';
is $p.VAR.^name, 'Proxy', '.VAR of a Proxy';

# `*.WHAT` is not curried.
is (*.WHAT).^name, 'Whatever', '*.WHAT is Whatever';

# The refused forms are compile-time errors.
throws-like 'say 5.WHAT(1)', X::Syntax::Argument::MOPMacro, macro => 'WHAT',
    'arguments to a macro';
throws-like 'say 5.?WHAT', X::Comp, message => /'Cannot use .?'/,
    '.? on a macro';

# Each macro on a few more receivers.
my Int @typed;
is @typed.WHAT.^name, 'Array[Int]', '.WHAT of a typed array';
is Int.DEFINITE, False, '.DEFINITE of a type object';
is Int.REPR, 'P6opaque', '.REPR';
is MY.WHO.^name, 'PseudoStash', '.WHO of a pseudo-package';
is $x.WHERE.^name, 'Int', '.WHERE';
is Failure.new.WHAT.^name, 'Failure', '.WHAT of a Failure does not throw';
is WHAT(5).^name, 'Int', 'the call form WHAT(x)';
role R { }
is (Int but R).DEFINITE, False, '.DEFINITE of a mixed-in type object';
is (Int but R)."WHAT"().^name, 'Int+{R}', 'a quoted .WHAT of a mixin';
my $aa = [1, 2]; my $bb = $aa; $aa does R;
is $bb.WHAT.^name, 'Array+{R}', '.WHAT sees a role composed onto a shared array';
my $pv := Proxy.new(FETCH => { 42 }, STORE => -> $, $ { });
is $pv.VAR.WHAT.^name, 'Proxy', '.VAR.WHAT of a Proxy is the Proxy';
