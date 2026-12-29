# A sub call that omits a named parameter with a coercion type (`Real() :$v`)
# binds its default, or its type object, on the light named path and in the
# specializing tier as the general binder does. The loops are long enough for
# the tier to compile the subs.
use Test;

plan 26;

class T { has $.a }
class Half { method Real() { 0.5 } }

sub constant(T:D $t, Real() :$v = 1) { $v + 1 }
sub chained(T:D $t, Real() :$v = 1, Real() :$w = $v) { "$v|$w" }
sub mixed-types($t, Real() :$v = 1, Int() :$w = $v) { "$v|{$w.raku}" }
sub none(T:D $t, Real() :$v) { $v }
sub definite($t, Int:D() :$v = 7) { $v }
sub list(Positional:D $w, Real() :$v = 2, Real() :$b = $v) { $w.elems * $v + $b }
sub renamed($t, Real() :value(:$v) = 3) { $v * 2 }
sub from-positional($p, Real() :$v = $p) { $v }
sub text($t, Str() :$s = 'x') { $s ~ '!' }
sub copied($t, Int() :$n is copy = 4) { $n++; $n }
sub computed($t, Real() :$v = 2 * 3) { $v }
sub twice(T:D $t, Real() :$v = 1, Int() :$n = 2) { $v * $n }
sub required($t, Int() :$n!) { $n + 1 }

my $t = T.new(a => 1);
my @w = <a b c>;

sub every(&code, $expected, $name) {
    my @got = (^400).map({ code() }).unique(with => &[eqv]);
    is-deeply @got, [$expected], $name;
}

every { constant($t) }, 2, 'a constant default';
every { constant($t, :v(2.5)) }, 3.5, 'a value of the type';
every { constant($t, :v('4')) }, 5, 'a value that is converted';
every { constant($t, :v(Half.new)) }, 1.5, 'an object that converts itself';
every { constant($t) }, 2, 'the constant default again';

every { chained($t) }, '1|1', 'a default that names another named parameter';
every { chained($t, :v(5)) }, '5|5', '... whose value was given';
every { chained($t, :v('6')) }, '6|6', '... and converted';
every { chained($t, :w(7)) }, '1|7', '... or not used';
every { mixed-types(1) }, '1|1', 'a default from a parameter of another type';
every { mixed-types(1, :v(2.7)) }, '2.7|2', '... converts the value';

every { none($t) }, Real, 'no default: the type object';
every { none($t, :v(1e0)) }, 1e0, '... or the value given';
every { definite(1) }, 7, 'a definite target type';
every { list(@w) }, 8, 'next to a container-typed positional';
every { list(@w, :v(3)) }, 12, '... with a value';
every { renamed(1) }, 6, 'a renamed parameter';
every { renamed(1, :value('5')) }, 10, '... with a converted value';
every { from-positional('12') }, 12, 'a default from an untyped positional is converted';
every { text(1) }, 'x!', 'a Str() parameter';
every { text(1, :s(5)) }, '5!', '... with a converted value';
every { copied(1) }, 5, 'an `is copy` parameter starts from its default each time';
every { computed(1) }, 6, 'a computed default';
every { twice($t) }, 2, 'two omitted ones';
every { required(1, :n('3')) }, 4, 'a required one';

my &by-value = &required;
throws-like { for ^400 { by-value(1) } }, X::AdHoc, message => /'named parameter' .* 'n'/,
    'a missing required one is an error';
