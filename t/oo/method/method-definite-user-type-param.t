use Test;

# A method parameter typed `A:D` with a user class takes the light call
# frame for an instance of exactly that class. Everything else must still be
# decided by the full binder, on every turn of one call site.

plan 14;

class A { has $.v = 1 }
class B is A { }
role R { }
class C does R { has $.v = 9 }
subset Odd of Int where * > 10;

class M {
    has $.sum is rw = 0;
    method one(A:D $a, Int:D $n)     { $a.v + $n }
    method keep(A:D $a)              { $!sum += $a.v; $a }
    method role(R:D $r)              { $r.v }
    method assign(A:D $a)            { $a = 3 }
    method nested(A:D $a)            { (^2).map({ $a.v + $_ }).sum }
    method sub-typed(Odd:D $n)       { $n }
    multi method mm(A:D $a, UInt $n) { "u{$a.v}$n" }
    multi method mm(A:D $a, Int $n)  { "i{$a.v}$n" }
    multi method mm(A:U $, Int $n)   { "type$n" }
}
my $m = M.new;
my $a = A.new(v => 5);

is (^300).map({ $m.one($a, $_) }).sum, 300 * 5 + (^300).sum, 'many calls';
is (A.new, B.new(v => 2), $a).map({ $m.one($_, 1) }).join(','), '2,3,6', 'a subclass instance at the same site';
for ^3 {
    throws-like { $m.one(A, 1) }, X::Parameter::InvalidConcreteness, 'the type object is refused';
}
throws-like { $m.one(3, 1) }, X::TypeCheck::Binding::Parameter, 'another type is refused';
ok $m.keep($a) === $a, 'the same object comes back';
is $m.sum, 5, 'the body ran once';
is $m.role(C.new), 9, 'a role';
dies-ok { $m.assign($a) }, 'the parameter is readonly';
is $m.nested($a), 11, 'a closure over the parameter';
is (11, 12).map({ $m.sub-typed($_) }).join(','), '11,12', 'a subset';
dies-ok { $m.sub-typed(3) }, 'a value outside the subset';
is (^4).map({ $m.mm($_ == 3 ?? A !! $a, $_ - 1) }).join(','), 'i5-1,u50,u51,type2', 'multi candidates by class, definedness and value';
