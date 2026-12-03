use Test;

# #20087: a `with` (or `without`) whose condition is a value expression -- a
# routine or method result, an operator -- binds a read-only topic, as rakudo
# binds the value: `$_ = ...` dies and `.VAR` is the value's type. A location
# (a variable, an element, an `is rw` routine or accessor) still aliases rw.
# Expectations are rakudo 2026.11's.

plan 14;

sub f { 3 }
class C { has $.a = 1; has $.b is rw = 1 }

throws-like { with f() { $_ = 4 } }, Exception, message => /'immutable value'/,
    'a routine result is read-only';
throws-like { with (3 + 0) { $_ = 4 } }, Exception, message => /'immutable value'/,
    'an operator result is read-only';
throws-like { with C.new.a { $_ = 2 } }, Exception, message => /'immutable value'/,
    'a read-only accessor is read-only';
with C.new.a { is .VAR.^name, 'Int', '... and has no Scalar' }
with f() { is $_ + 1, 4, 'a read-only topic still reads' }

{
    my $x = 4;
    with $x { $_ = 9 }
    is $x, 9, 'a variable is aliased';
}
{
    my @a = 1, 2;
    with @a[0] { $_ = 9 }
    is-deeply @a, [9, 2], 'an array element is aliased';
}
{
    my %h = a => 1;
    with %h<a> { $_ = 9 }
    is %h<a>, 9, 'a hash element is aliased';
}
{
    my $s = 1;
    sub g is rw { $s }
    with g() { $_ = 9 }
    is $s, 9, 'an is rw routine is aliased';
}
{
    my %h;
    sub slot($k) is rw { %h{$k} }
    without slot(4) { $_ = 5 }
    is %h<4>, 5, '... a missing entry it returns too';
}
{
    my $c = C.new;
    with $c.b { $_ = 7 }
    is $c.b, 7, 'an is rw accessor is aliased';
}
{
    my $r;
    with 3 { $r = .VAR.^name }
    is $r, 'Int', 'a literal is read-only as before';
}
{
    # `//`, `||`, `&&` and `?? !!` hand back the operand they chose, container
    # and all, so their topic is not read-only (zef's
    # `with $!ver // $!version { ... $_ = ... }`).
    my $a = 1;
    lives-ok { with $a // 2 { $_ = 5 } }, 'a // over a variable is not read-only';
    throws-like { with 1 // 2 { $_ = 5 } }, Exception, message => /'immutable value'/,
        '... over two values it is';
}
