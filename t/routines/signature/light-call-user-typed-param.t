use Test;

# A sub whose positional parameter is typed with a user class or role binds on
# the light call path, checking the type through the routine's parameter type
# cache (ADR-22584). Every answer here is rakudo's.

plan 20;

role R { }
class C does R { has $.v }
class D is C { }
class E { }

sub by-class(C $x) { $x.v }
sub by-role(R $x) { $x.^name }
sub ident(C $x) { $x }
sub two(C $a, E $b) { $a.v ~ '/' ~ $b.^name }

# Accepts the class, a subclass, a role doer, and the type objects.
is by-class(C.new(v => 1)), 1, 'class instance binds';
is by-class(D.new(v => 2)), 2, 'subclass instance binds';
is by-role(C.new), 'C', 'role doer binds';
is by-role(D.new), 'D', 'role doer subclass binds';
is ident(C).^name, 'C', 'type object binds';
is two(C.new(v => 3), E.new), '3/E', 'two user-typed params';

# Rejects others, with the general binder's error.
throws-like { by-class(E.new) }, X::TypeCheck::Binding::Parameter,
    'wrong class dies';
my $int = 42;
throws-like { by-class($int) }, X::TypeCheck::Binding::Parameter,
    'builtin value dies';
throws-like { by-role(E.new) }, X::TypeCheck::Binding::Parameter,
    'non-doer dies for a role';
throws-like { two(C.new, C.new) }, X::TypeCheck::Binding::Parameter,
    'second param checked too';
try by-class(E.new);
is $!.message, "Type check failed in binding to parameter '\$x'; expected C but got E (E.new)", 'error message';
is $!.expected.^name, 'C', 'error carries the expected type';

# The same call alternating accept / reject stays correct (memo per class).
my @r = (C.new(v => 7), E.new, D.new(v => 8)).map: -> $o {
    (try by-class($o)) // 'fail'
};
is-deeply @r, [7, 'fail', 8], 'alternating arguments';

# A lexical class of the same name in the caller does not change what the
# callee's signature means.
{
    my class C { has $.v = 'inner' }
    throws-like { by-class(C.new) }, X::TypeCheck::Binding::Parameter,
        "caller's lexical C is not the callee's C";
}

# A sub inside a block with its own lexical class sees that class.
{
    my class L { has $.n = 5 }
    sub uses-lexical(L $l) { $l.n }
    is uses-lexical(L.new), 5, 'lexical class param binds';
    throws-like { uses-lexical(C.new) }, X::TypeCheck::Binding::Parameter,
        'lexical class param rejects others';
}

# A mixin made later still answers by its own class.
my $m = E.new but R;
is by-role($m), $m.^name, 'runtime mixin of the role binds';

# A class declared at run time, after the first calls, is checked by its
# own composition.
role R2 { }
sub by-r2(R2 $x) { 'ok' }
throws-like { by-r2(E.new) }, X::TypeCheck::Binding::Parameter,
    'E is not R2';
my $f = EVAL 'class F does R2 { }; F.new';
is by-r2($f), 'ok', 'a class declared later binds';

# Package-qualified type names.
class Outer::Inner { }
sub qual(Outer::Inner $i) { 'q' }
is qual(Outer::Inner.new), 'q', 'qualified type name binds';
