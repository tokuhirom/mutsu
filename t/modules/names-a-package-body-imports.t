use Test;
use lib 't/lib';

# A name that the body of a module or class imports ends with that body.
# Outside it, a constant of that name means what it did before, also in
# `NAME[..]`. Inside it, the signatures name what the import brought.

plan 42;

constant AT = Array;
role RT[::T] { method pn { "own" } }
sub own-array(AT $x --> AT) { $x }

module Body {
    use BodyImportConstants;
    use BodyImportConstants :x;
    our sub named { AT.^name }
    our sub takes(AT $h) { AT[Int].^name ~ ' ' ~ $h.^name }
    our sub gives(--> AT) { my %h = a => 1; %h }
    our sub gives-my(--> MT) { {a => 1} }
    our sub gives-class(--> OC) { In.new }
    our sub takes-str(ST $x) { $x }
    our sub takes-even(EC $x) { $x }
    our sub defined(--> ST:D) { "s" }
    our sub wrong(--> ST) { 5 }
    our sub declares { my OC $x .= new; $x.^name }
    our sub typed-array { my ST @a = "a"; @a.^name }
    our sub role-of { (5 but RT[Int]).pn }
    class K {
        has OC $.o;
        has ST $.s = "q";
        method m(ST $z --> OC) { In.new }
        method n(MT $h) { $h.elems }
    }
}

is Body::named(), 'Hash', 'the import inside the body';
is Body::takes({}), 'Hash[Int] Hash', 'a parameter of the imported type';
is Body::gives().^name, 'Hash', 'a return type';
is Body::gives-my().^name, 'Hash', 'a return type that is a `my constant`';
is Body::gives-class().^name, 'BodyImportConstants::Out::In', 'a constant naming a class';
is Body::takes-str('x'), 'x', 'a constant with an export tag';
dies-ok { Body::takes-str(5) }, '... which still checks';
is Body::takes-even(4), 4, 'a constant naming a subset';
dies-ok { Body::takes-even(3) }, '... which still checks';
is Body::defined(), 's', 'a return type with a smiley';
throws-like { Body::wrong() }, X::TypeCheck::Return, 'a wrong return value', message => /Str/;
is Body::declares(), 'BodyImportConstants::Out::In', 'the type of a variable';
is Body::typed-array(), 'Array[Str]', 'the type of an array';
is Body::role-of(), 'Int', 'a parameterized role';
my $k = Body::K.new;
is $k.s, 'q', 'the type of an attribute';
is $k.m('z').^name, 'BodyImportConstants::Out::In', 'the signature of a method';
dies-ok { $k.m(3) }, '... which still checks';
is $k.n({a => 1}), 1, 'a method with a `my constant`';

is AT[Int].^name, 'Array[Int]', 'the own constant after the body';
is (5 but RT[Int]).pn, 'own', 'the own role after the body';
is own-array([1]), [1], 'the own type in a signature';
{ is AT[Str].^name, 'Array[Str]', 'the own constant in a block' }
my AT $q = [2];
is $q, [2], 'the own type of a variable';
is EVAL('AT[Int].^name'), 'Array[Int]', 'the own constant in an EVAL';

class Held {
    use BodyImportConstants;
    method m(AT $z --> AT) { $z }
    sub p(--> AT) { {b => 1} }
    method q { p() }
}
is Held.m({a => 1}).^name, 'Hash', 'a method of a class whose body imports';
is Held.q.^name, 'Hash', 'a sub of a class whose body imports';
is AT[Int].^name, 'Array[Int]', 'the own constant after a class';

module Native {
    use NativeCall;
    our sub c(--> CArray) { CArray[int32].new(1, 2) }
    our sub p(--> Pointer) { 5 }
}
is Native::c().elems, 2, 'CArray as a return type';
throws-like { Native::p() }, X::TypeCheck::Return, 'Pointer as a return type';

# What a scope inside the body declares hides the import of its name.
module Inner {
    use BodyImportConstants;
    our sub constant-in-sub { my constant AT = Num; my AT $x = 1e0; $x }
    our sub subset-in-sub { my subset EC of Cool; my EC $x = 5; $x }
    { my constant AT = Num; our sub constant-around(--> AT) { 1e0 } }
    our sub capture(::AT $x, AT $y) { $y.^name ~ $x.^name }
    our sub variables { my IT $x = 3; my IT @y = 1, 2; "$x {@y.^name}" }
    our sub signature(IT $x --> IT) { $x }
}
is Inner::constant-in-sub(), 1e0, 'a constant of the sub';
is Inner::subset-in-sub(), 5, 'a subset of the sub';
is Inner::constant-around(), 1e0, 'a constant of a block around the sub';
is Inner::capture(1, 2), 'IntInt', 'a type capture of the signature';
is Inner::variables(), '3 Array[Int]', 'variables typed with a `my constant`';
is Inner::signature(4), 4, 'a signature with a `my constant`';
dies-ok { Inner::signature('x') }, '... which still checks';

# A constant that holds a value is what the sub returns.
module Values {
    use BodyImportConstants;
    our sub empty(--> KV) { return }
    our sub other(--> KV) { my $x = 1 }
    our sub mine(--> MK) { }
}
is Values::empty(), 8, 'a return value, after `return`';
is Values::other(), 8, '... and after a statement';
is Values::mine(), 9, '... from a `my constant`';
{
    use BodyImportConstants;
    module Both { use BodyImportConstants; our sub v(--> KV) { return } }
    is Both::v(), 8, '... imported around the body too';
}

# A constant that the body itself declares ends with it as well.
module Declares { constant AT = Str; our sub named { AT.^name } }
is AT[Int].^name, 'Array[Int]', "the own constant after a body's of its name";
is Declares::named(), 'Str', '... which the body keeps';
