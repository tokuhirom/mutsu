use v6;
use Test;

plan 46;

# Issue #23304: a `Nil` assigned into an `@` or `%` attribute becomes what an
# element of it resets to, and a lone `Nil` makes no hash.

# --- initializers ---------------------------------------------------------
{
    class TypedHash { has Int %.h = a => Nil, b => 1 }
    is-deeply TypedHash.new.h<a>, Int, 'typed hash initializer: the value type';
    is TypedHash.new.h<b>, 1, 'typed hash initializer: the other element';
    class PlainHash { has %.h = a => Nil }
    is-deeply PlainHash.new.h<a>, Any, 'untyped hash initializer: Any';
    ok PlainHash.new.h<a>:exists, 'untyped hash initializer: the key is there';
    class DefaultHash { has %.h is default(4) = a => Nil }
    is-deeply DefaultHash.new.h<a>, 4, 'hash with a default: the default';
    class TypedArray { has Int @.h = 1, Nil }
    is-deeply TypedArray.new.h[1], Int, 'typed array initializer';
    is TypedArray.new.h.elems, 2, 'typed array initializer: both elements';
    class PlainArray { has @.h = 1, Nil }
    is-deeply PlainArray.new.h[1], Any, 'untyped array initializer';
    class DefaultArray { has @.h is default(4) = 1, Nil }
    is-deeply DefaultArray.new.h[1], 4, 'array with a default';
    class KeyedHash { has Int %.h{Int} = 1 => Nil }
    is-deeply KeyedHash.new.h{1}, Int, 'hash with a key type';
    class Listed { has Int %.h = "a", Nil, "b", 1 }
    is-deeply Listed.new.h<a>, Int, 'keys and values listed in turn';
}

# --- constructor arguments ------------------------------------------------
{
    class ArgHash { has Str %.h }
    is-deeply ArgHash.new(h => (a => Nil)).h<a>, Str, 'constructor argument: a pair';
    is-deeply ArgHash.new(h => (a => Nil, b => "x")).h<a>, Str, 'constructor argument: a list';
    is-deeply ArgHash.new(h => (a => Nil, b => "x")).h<b>, "x", '... and its other element';
    class ArgDefault { has %.h is default(4) }
    is-deeply ArgDefault.new(h => (a => Nil, b => 1)).h<a>, 4, 'constructor argument: a default';
    class ArgArray { has Int @.h }
    is-deeply ArgArray.new(h => (1, Nil)).h[1], Int, 'constructor argument: an array';
    class Blessed { has Int %.h; method new { self.bless(h => (a => Nil)) } }
    is-deeply Blessed.new.h<a>, Int, 'bless';
    class Cloned { has Int %.h }
    is-deeply Cloned.new.clone(h => (a => Nil)).h<a>, Int, 'clone';
}

# --- assignments ----------------------------------------------------------
{
    class Rw { has Int %.h is rw; has Int @.a is rw; has %.d is rw is default(4) }
    my $c = Rw.new;
    $c.h = a => Nil;
    is-deeply $c.h<a>, Int, 'assignment through a hash accessor';
    $c.a = 1, Nil;
    is-deeply $c.a[1], Int, 'assignment through an array accessor';
    $c.d = a => Nil;
    is-deeply $c.d<a>, 4, 'assignment through an accessor: a default';

    class Inside { has Int %.h; method m { %!h = a => Nil, b => 2; %!h } }
    is-deeply Inside.new.m<a>, Int, 'assignment in a method';
    class Built { has Int %.h; submethod BUILD { %!h = a => Nil } }
    is-deeply Built.new.h<a>, Int, 'assignment in BUILD';
}

# --- where the attribute comes from ---------------------------------------
{
    role HashRole { has Int %.h = a => Nil }
    class DoesIt does HashRole { }
    is-deeply DoesIt.new.h<a>, Int, 'from a role';
    is-deeply HashRole.new.h<a>, Int, 'from a punned role';
    class Parent { has Int %.h = a => Nil }
    class Child is Parent { }
    is-deeply Child.new.h<a>, Int, 'from a parent';
    class OtherBuild { has Int %.h = a => Nil; has $.z = 1; submethod BUILD { } }
    is-deeply OtherBuild.new.h<a>, Int, 'in a class with a BUILD';
    class OfClass { my Int %.h = a => Nil }
    is-deeply OfClass.h<a>, Int, 'of the class itself';
}

# --- a lone Nil makes no hash ---------------------------------------------
sub odd(&code, $what) {
    throws-like &code, X::Hash::Store::OddNumber, $what;
}
{
    class NilInit { has %.h = Nil }
    odd { NilInit.new }, 'has %.h = Nil';
    class IntInit { has %.h = 5 }
    odd { IntInit.new }, 'has %.h = 5';
    class Target { has %.h is rw; method m { %!h = Nil } }
    odd { Target.new(h => Nil) }, '.new(h => Nil)';
    odd { Target.new(h => 5) }, '.new(h => 5)';
    odd { Target.new.m }, '%!h = Nil';
    odd { my $c = Target.new; $c.h = Nil }, '$c.h = Nil';

    odd { my %h = Nil }, 'my %h = Nil';
    odd { my %h; %h = Nil }, '%h = Nil';
    odd { my Int %h = Nil }, 'my Int %h = Nil';
    odd { our %oh = Nil }, 'our %h = Nil';
    odd { state %h = Nil }, 'state %h = Nil';
    odd { sub n { Nil }; my %h = n }, 'a sub that returns Nil';
    odd { sub f(%p) { %p = Nil }; my %g; f(%g) }, 'a parameter';
}

# --- type checks ----------------------------------------------------------
{
    my \E = X::TypeCheck::Binding::Parameter;
    throws-like { sub f(%h = Nil) { }; f }, E, 'a % parameter';
    throws-like { sub f(@h = Nil) { }; f }, E, 'an @ parameter';
    throws-like { sub f(:%h = Nil) { }; f }, E, 'a named parameter';
    throws-like { our %ih{Int} = "a" => 1 }, E, 'a key of our %h{Int}';
    is do { sub f(%h = :a) { %h<a> }; f }, True, 'a Pair is Associative';
}
