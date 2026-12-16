use Test;

# ADR-22082: a MOP macro written as a plain identifier call is a primitive on
# the value, not a method call; every other spelling is ordinary dispatch.

plan 26;

class C { method WHAT { 'mine' } }
my $n = 'WHAT';

# The plain call never reaches a user method; the other spellings do.
is C.new.WHAT.^name, 'C', 'plain .WHAT ignores a user method WHAT';
is C.new."WHAT"(), 'mine', 'a quoted call reaches the user method';
is C.new."$n"(), 'mine', 'a dynamic name reaches the user method';
is (C.new,)».WHAT.join, 'mine', 'a hyper call reaches the user method';
is C.new.C::WHAT, 'mine', 'a qualified call reaches the user method';
is C.new.Mu::WHAT.^name, 'C', 'Mu::WHAT answers the type of the invocant';

# No autothreading; the call form compiles to the same op.
is any(1, 2).WHAT.^name, 'Junction', '.WHAT of a Junction does not autothread';
is (1, 2)».WHAT.map(*.^name).join(','), 'Int,Int', 'hyper .WHAT on values';
is WHAT(5).^name, 'Int', 'the call form WHAT(x)';
is (*.WHAT).^name, 'Whatever', '*.WHAT is not curried';

# A Proxy operand describes the value it FETCHes.
my $p := Proxy.new(FETCH => { 42 }, STORE => -> $, $ { });
is $p.WHAT.^name, 'Int', '.WHAT of a Proxy is the FETCHed value\'s type';

# Each macro on a few receivers.
my Int @a;
is @a.WHAT.^name, 'Array[Int]', '.WHAT of a typed array';
is Int.DEFINITE, False, '.DEFINITE of a type object';
is 5.DEFINITE, True, '.DEFINITE of a value';
is Int.REPR, 'P6opaque', '.REPR';
is 5.HOW.^name, 'Perl6::Metamodel::ClassHOW', '.HOW';
is Int.WHO.^name, 'Stash', '.WHO of a type';
is MY.WHO.^name, 'PseudoStash', '.WHO of a pseudo-package';
my $x = 3;
is $x.WHERE.^name, 'Int', '.WHERE';
is Failure.new.WHAT.^name, 'Failure', '.WHAT of a Failure does not throw';

# Mu declares every macro as a method too.
ok Mu.^can($_), "Mu.^can('$_')" for <WHAT HOW VAR>;
is Mu.^find_method('WHAT')(5).^name, 'Int', '.^find_method(\'WHAT\') is callable';

# The refused forms are compile-time errors.
throws-like '5.WHAT(1)', X::Syntax::Argument::MOPMacro, macro => 'WHAT',
    'arguments to a MOP macro';
throws-like '5.?WHAT', X::Comp, message => 'Cannot use .? on a non-identifier method call',
    '.? on a MOP macro';
