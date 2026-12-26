use v6;
use Test;
use lib 't/lib';
use EnumRoleAccessor;

# A method that a role adds may take the role's type parameter `Enum`. Rakudo
# ranks it while `Enum` is still generic: below `Any`, but wider than `Int` or
# `Cool` (Trait::Enum).

plan 11;

enum Foo <A B C>;
class Holder { has $.enum-w is rw is enum(Foo) }

my $h = Holder.new(enum-w => 1);
is $h.w, B, "the reader";
$h.w(A);
is +$h.enum-w, 0, "an enum value is taken";
$h.w(2);
is $h.enum-w, 2, "and so is an Int";
is $h.w, C, "the reader again";

role Adder[::T, @which] {
    method add-to(Mu $p) {
        my @c = (method (T:D $e) { "T" }), (method (Int:D $e) { "Int" }),
                (method (Cool:D $e) { "Cool" }), (method (Any:D $e) { "Any" }),
                (method (Mu:D $e) { "Mu" }), (method ($e) { "untyped" });
        $p.^add_multi_method('w', @c[$_]) for @which;
        $p.^compose;
    }
}
sub winner(*@which) {
    my $class = Metamodel::ClassHOW.new_type(:name<Made>);
    (class { } but Adder[Foo, @which]).add-to($class);
    $class.w(A)
}
is winner(0, 1), "Int", "Int is narrower";
is winner(1, 0), "Int", "in either order";
is winner(2, 0), "Cool", "so is Cool";
is winner(3, 0), "T", "Any is wider";
is winner(0, 4), "T", "so is Mu";
is winner(5, 0), "T", "and no type";
is winner(0), "T", "alone it takes the value";
