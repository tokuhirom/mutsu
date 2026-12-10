use Test;

# A role mixed into a routine (`&foo does R`) keeps its attributes in the
# mixin, and `$!v` there is a Scalar container like an instance attribute's
# (#20926): an `is rw` argument writes it, a `:=` bind aliases it, and the
# attribute's type and default travel with the container. NativeCall's
# `role Native` passes its `$!variadic` this way.

plan 8;

sub set-rw($x is rw, $v) { $x = $v }
my sub set-later($sig, $x is rw, &r?) { $x = True; 1 }

role N {
    has $!v = 1;
    has Int $!typed = 2;
    has Bool $!variadic;
    has $!dflt is default(42) = 3;
    method rw-arg      { set-rw($!v, 5); $!v }
    method bind        { my $c := $!v; $c = 8; $!v }
    method var-name    { $!v.VAR.^name }
    method typed-rw    { set-rw($!typed, 'str'); CATCH { default { return .^name } }; $!typed }
    method typed-bind  { my $c := $!typed; $c = 's'; CATCH { default { return .^name } }; $!typed }
    method native-like { my Mu $q := set-later(self, $!variadic, sub { }); $!variadic }
    method nil-default { set-rw($!dflt, Nil); $!dflt }
}

sub foo() { }
&foo does N;

is &foo.rw-arg, 5, 'an is rw argument writes a routine mixin attribute';
is &foo.bind, 8, 'a := bind aliases the attribute';
is &foo.var-name, 'Scalar', 'the attribute is a Scalar';
is &foo.typed-rw, 'X::TypeCheck::Assignment', 'an rw write checks the attribute type';
is &foo.typed-bind, 'X::TypeCheck::Assignment', 'a bound write checks the attribute type';
is &foo.native-like, True, 'an undefined typed attribute passed rw is written';
is &foo.nil-default, 42, 'Nil through the container resets to the default';

class K { }
is (K.new but N).rw-arg, 5, 'an instance mixin keeps working';
