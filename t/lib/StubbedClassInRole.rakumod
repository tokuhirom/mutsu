unit role StubbedClassInRole;
my class Outer {...}
my role Carrier { has Outer $.owner is rw; }
my class Outer {
    my class Inner does Carrier { method answer { 42 } }
    has Inner $!inner;
    method inner { $!inner //= Inner.new }
}
method outer-inner { Outer.new.inner }
