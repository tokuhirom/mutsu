use Test;
use lib $?FILE.IO.parent(2).child('lib');
use NearerPackageEnumConst;
use NearerPackageEnum;

# The code of a regex reads the enum key of the package around it, and not a
# constant from outside that package: one the program imported, or declared.

plan 33;

module Here {
    enum EE (KV => 87);
    class M {
        has $.a = ("a" ~~ /a { make KV }/).made;
        method m { ("a" ~~ /a { make KV }/).made }
        method p(\KV) { ("a" ~~ /a { make KV }/).made }
        method r { rx/a { make KV }/ }
    }
    our sub f { ("a" ~~ /a { make KV }/).made }
    our sub g { my \KV = 66; ("a" ~~ /a { make KV }/).made }
}
is Here::M.new.a, 'KV', 'imported constant: an attribute default';
is Here::M.m, 'KV', 'a method';
is Here::M.p(64), 64, 'a parameter of the method is nearer';
is ("a" ~~ Here::M.r).made, 'KV', 'a regex matched outside the package';
is Here::f(), 'KV', 'a sub';
is Here::g(), 66, 'a variable of the sub is nearer';
is KV, 7, 'the program reads the constant';
is ("a" ~~ /a { make KV }/).made, 7, 'also in a regex';

{
    constant KW = 5;
    module There {
        enum EE (KW => 88);
        class M {
            has $.a = ("a" ~~ /a { make KW }/).made;
            method m { ("a" ~~ /a { make KW }/).made }
        }
    }
    is There::M.new.a, 'KW', 'a constant of the program: an attribute default';
    is There::M.m, 'KW', 'a method';
    is KW, 5, 'the constant';
}

my $m = NearerPackageEnum::A::M.new;
is $m.a, 'KV', 'a module: an attribute default';
is $m.b, 'KV', 'a default without a regex';
is $m.m, 'KV', 'a method';
is $m.s, 'KV', 'a substitution';
is $m.p(63), 63, 'a parameter';
is NearerPackageEnum::A::f(), 'KV', 'a sub';
is NearerPackageEnum::A::g(), 66, 'a variable of the sub';
is NearerPackageEnum::A::h(), 65, 'a parameter of a block around';
is NearerPackageEnum::B::In::s(), 7, 'a class that imports the constant';

# A block of the package's body, in no routine.
module Blocks {
    enum EE (KV => 87);
    our $param = (-> \KV { ("a" ~~ /a { make KV }/).made })(64);
    our $plain = (-> $x { ("a" ~~ /a { make KV }/).made })(64);
    class M { has $.a = (-> \KV { ("a" ~~ /a { make KV }/).made })(63) }
}
is $Blocks::param, 64, 'a parameter of a block in the body of a package';
is $Blocks::plain, 'KV', 'a block without one';
is Blocks::M.new.a, 63, 'a parameter of a block in an attribute default';

# A constant that the code of a rule declares, and one of the package itself.
module Nearer {
    enum EE (KV => 87);
    grammar G { token TOP { a { make do { my constant KV = 62; ("a" ~~ /a { make KV }/).made } } } }
    module In {
        constant KV = 61;
        class M { has $.a = ("a" ~~ /a { make KV }/).made; method m { ("a" ~~ /a { make KV }/).made } }
    }
}
is Nearer::G.parse('a').made, 62, 'a constant in the code of a rule';
is Nearer::In::M.new.a, 61, 'a constant of a package inside: an attribute default';
is Nearer::In::M.m, 61, 'a method';

# The variables of a routine, for a rule declared in it and for blocks in the
# code of a regex.
constant KX = 5;
module Inner {
    enum EE (KX => 87);
    grammar G { token TOP { a { make (try { KX.gist }) } } }
    our sub g(\KX) { my regex r { a { make KX } }; ("a" ~~ /<r>/)<r>.made }
    our sub h { my \KX = 64; my regex r { a { make KX } }; ("a" ~~ /<r>/)<r>.made }
    our sub i { my regex r { a { make (try { KX.gist }) } }; ("a" ~~ /<r>/)<r>.made }
    our sub j(\KX) { ("a" ~~ /a { make (try { KX.gist }) }/).made }
    our sub k(\KX) { ("a" ~~ /a { make (1,).map({ KX }).head }/).made }
    our sub l { ("a" ~~ /a { my \KX = 62; make (1,).map({ KX }).head }/).made }
}
is Inner::G.parse('a').made, 'KX', 'a block in the code of a rule';
is Inner::g(66), 66, 'a rule in a sub: its parameter';
is Inner::h(), 64, 'its variable';
is Inner::i(), 'KX', 'neither';
is Inner::j(65), '65', 'a block in the code: a parameter of the sub';
is Inner::k(63), 63, 'the block of a map';
is Inner::l(), 62, 'a variable of the code itself';
