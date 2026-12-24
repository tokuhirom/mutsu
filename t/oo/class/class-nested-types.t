use v6.d;
use Test;

# A type declared in a `my` class is a type in the methods of that class (#23534).
plan 8;

my class F {
    class Frog { }
    role Rr { }
    enum Color <red green>;
    method scalar { my Frog $f = Frog.new; $f.^name }
    method construct { my Frog $f .= new; $f ~~ Frog }
    method array { my Frog @f; @f.push(Frog.new); @f.elems }
    method role { my Rr $r = Rr.new; $r ~~ Rr }
    method enum { my Color $c = green; $c.key }
    method param(Frog $f) { $f.^name }
    method call { self.param(Frog.new) }
    method wrong { my Frog $f = 3 }
}
is F.scalar, 'F::Frog', 'a typed scalar';
ok F.construct, '`.= new`';
is F.array, 1, 'a typed array';
ok F.role, 'a role';
is F.enum, 'green', 'an enum';
is F.call, 'F::Frog', 'a parameter';
throws-like { F.wrong }, X::TypeCheck::Assignment, message => /'expected F::Frog but got Int'/,
    'a wrong value is refused under the full name';
my $inner = do { my class G { class H { }; method m { my H $h = H.new; $h.^name } }; G.m };
is $inner, 'G::H', 'in a class of a block';
