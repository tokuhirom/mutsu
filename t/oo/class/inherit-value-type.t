use Test;

# A user subclass of an immutable built-in type (`class A is Int`) is a value
# type too: it can be constructed, and it is identified by its class and value.

plan 48;

{
    my class C is Complex { method twice { self * 2 } }
    is C.new(1, 2).gist, '1+2i', 'a Complex subclass takes the two parts';
    is C.new(1, 2).raku, '<1+2i>', '.raku of it';
    is C.new.raku, '<0+0i>', 'no argument is zero';
    is C.new(1, 2).^name, 'C', 'it keeps its class';
    is C.new(1, 2).re, 1, '.re';
    is C.new(1, 2).im, 2, '.im';
    is C.new(1, 2) + 1, 2+2i, 'arithmetic reads the number';
    is C.new(1, 2).twice, 2+4i, 'a method of the class reads self as a number';
    ok C.new(1, 2) == 1+2i, '== compares the number';
    dies-ok { C.new(1) }, 'one part is refused';
}

{
    my class F is FatRat { }
    is F.new(1, 2).raku, 'F.new(1, 2)', '.raku of a FatRat subclass';
    is F.new.raku, 'F.new(0, 1)', 'no argument is zero';
    is F.new(1, 2).^name, 'F', 'it keeps its class';
    is (F.new(1, 2) + 1).^name, 'FatRat', 'arithmetic answers a FatRat';
    is F.new(2, 4).nude, (1, 2), 'the fraction is reduced';
}

{
    my class I is Int { has $.x }
    my class N is Num { }
    my class R is Rat { }
    my class F is FatRat { }
    my class C is Complex { }
    my class S is Str { }
    is I.new(3).WHICH, 'I|3', 'WHICH of an Int subclass';
    is N.new(1.5e0).WHICH, 'N|1.5', 'WHICH of a Num subclass';
    is R.new(1, 2).WHICH, 'R|1/2', 'WHICH of a Rat subclass';
    is F.new(1, 2).WHICH, 'F|1/2', 'WHICH of a FatRat subclass';
    is C.new(1, 2).WHICH, 'C|1|2', 'WHICH of a Complex subclass';
    is S.new(:value<ab>).WHICH, 'S|ab', 'WHICH of a Str subclass';
    isa-ok I.new(3).WHICH, ValueObjAt, 'WHICH is a ValueObjAt';

    ok I.new(3) === I.new(3), '=== of equal Int subclass instances';
    ok I.new(3, :x(1)) === I.new(3, :x(2)), 'other attributes do not count';
    nok I.new(3) === I.new(4), '=== of different ones';
    nok I.new(3) === 3, '=== with a plain Int';
    ok N.new(1.5e0) === N.new(1.5e0), '=== of a Num subclass';
    ok R.new(1, 2) === R.new(1, 2), '=== of a Rat subclass';
    ok F.new(1, 2) === F.new(1, 2), '=== of a FatRat subclass';
    ok C.new(1, 2) === C.new(1, 2), '=== of a Complex subclass';
    ok S.new(:value<ab>) === S.new(:value<ab>), '=== of a Str subclass';

    is set(I.new(3), I.new(3), 3).elems, 2, 'a Set holds equal instances once';
    my %h{Any};
    %h{S.new(:value<a>)} = 1;
    is %h{S.new(:value<a>)}, 1, 'an object hash finds an equal key';
    is (I.new(3), I.new(3)).unique.elems, 1, 'unique';
}

{
    my class D is Date { }
    my class T is DateTime { }
    ok D.new(2024, 1, 2) === D.new(2024, 1, 2), '=== of a Date subclass';
    nok D.new(2024, 1, 2) === Date.new(2024, 1, 2), 'not a plain Date';
    is set(D.new(2024, 1, 2), D.new(2024, 1, 2)).elems, 1, 'in a Set';
    ok T.new(:2024year) === T.new(:2024year), '=== of a DateTime subclass';
}

throws-like 'class A is Bool { }', X::Inheritance::Unsupported, 'is Bool',
    message => 'Bool does not support inheritance, so A cannot inherit from it';
throws-like 'enum E <a b>; class A is E { }', X::Inheritance::Unsupported, 'is an enum';
throws-like 'class A is Order { }', X::Inheritance::Unsupported, 'is a core enum';
throws-like 'class A { also is Bool }', X::Inheritance::Unsupported, 'also is Bool';
throws-like 'role A is Bool { }', X::Inheritance::Unsupported, 'role is Bool';
throws-like 'class A is Iterator { }', Exception, 'is Iterator',
    message => /"can't pun role Iterator because it has required methods: pull-one"/;
throws-like 'class A is Iterable { }', Exception, 'is Iterable',
    message => /"can't pun role Iterable because it has required methods: iterator"/;
throws-like 'role R { method x {...} }; class A is R { }', Exception, 'is a role with a stub',
    message => /"can't pun role R because it has required methods: x"/;
lives-ok { EVAL 'class A does Iterator { method pull-one { IterationEnd } }; A.new' }, 'does Iterator';
lives-ok { EVAL 'my class Order { }; class B is Order { }; B.new' }, "a user's class of a core enum's name";
