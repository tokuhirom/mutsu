use Test;

plan 10;

# `.defined`, `.DEFINITE` and `.WHICH` on an inline receiver with no
# dispatch shape (an attribute holding a type object or a closure) take the
# shapeless lane; a user method of that name must still win.
class K {
    has Callable $!unset;
    has $!code = -> $a { $a };
    method unset-defined() { $!unset.defined }
    method code-defined() { $!code.defined }
    method code-definite() { $!code.DEFINITE }
    method unset-which() { $!unset.WHICH.Str }
}

my $k = K.new;
nok $k.unset-defined, 'an unset typed attribute is not defined';
ok $k.code-defined, 'a stored closure is defined';
ok $k.code-definite, 'a stored closure is DEFINITE';
is $k.unset-which, Callable.WHICH.Str, 'WHICH of an unset typed attribute';

class Odd {
    method defined() { 'mine' }
}
class Holder {
    has Odd $!o;
    has $!i = Odd.new;
    method type-defined() { $!o.defined }
    method inst-defined() { $!i.defined }
}
my $h = Holder.new;
is $h.type-defined, 'mine', 'a user defined() answers its type object';
is $h.inst-defined, 'mine', 'a user defined() answers its instance';

my @seen;
for ^3 {
    my $c = -> { 1 };
    @seen.push: $c.defined;
}
is @seen.join(','), 'True,True,True', 'repeated calls on fresh closures';

sub f() { 1 }
ok &f.defined, 'a named sub is defined';
my $m = method () { 1 };
ok $m.defined, 'a method object is defined';
ok (* + 1).defined, 'a WhateverCode is defined';
