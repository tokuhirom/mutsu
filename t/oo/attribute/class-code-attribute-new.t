use Test;

# A class with an untyped `&` attribute is built by the default constructor's
# fast path; these pin what it stores and what it leaves unset, against the
# general constructor's answers.

plan 14;

class A { has &.f }
is A.new.f.raku, 'Callable', 'an unset & attribute holds Callable';
is A.new(f => -> $x { $x * 2 }).f.(21), 42, 'a provided block is stored';

class B { has &.f is required; has $.n = 3 }
is B.new(f => { 7 }).f.(), 7, 'a required & attribute';
throws-like { B.new }, X::Attribute::Required, 'an unprovided required & attribute dies';

class C { has &!g; method run($x) { &!g($x) }; submethod BUILD(:&!g) { } }
is C.new(g => -> $x { $x + 1 }).run(1), 2, 'BUILD binds a & attribute';

class D { has &.f = { 42 } }
is D.new.f.(), 42, 'a & attribute default';
is D.new(f => { 1 }).f.(), 1, 'a provided value beats the default';

my $sub = sub ($x) { $x ~ "!" };
class E { has &.f; has $.lo; method twin { E.new(:&!f, :$!lo) } }
my $e = E.new(f => $sub, lo => 1);
is $e.twin.f.("hi"), 'hi!', ':&!f passes the code on';
for ^300 { $e = $e.twin }
is $e.f.("x"), 'x!', 'the code survives repeated construction';
is $e.lo, 1, 'the other attribute too';
ok $e.f === $sub, 'the very same code object is stored';

class F is E { has $.extra }
my $fo = F.new(f => $sub, extra => 5);
is $fo.f.("y"), 'y!', 'a & attribute of a parent class';
is $fo.extra, 5, 'with the child attribute';

class G { has &.f; method call-it { &!f() } }
is G.new(f => { 'called' }).call-it, 'called', 'a stored block is callable through &!f';
