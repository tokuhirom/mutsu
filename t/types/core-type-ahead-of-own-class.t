use Test;

# A type name means what the scope holds where it is written: ahead of a
# `my class Range` it is the core `Range`, in the same block too (#24407).

plan 27;

{
    sub e(Range:D \a) { 1 }
    sub u(Range:U $a) { 1 }
    sub m($a) { $a ~~ Range }
    sub w($a) { given $a { when Range { 'range' }; default { 'other' } } }
    sub made { Range.new(1, 2) }
    my $core = Range;
    my class Range { method own { 7 } }

    is e(1..2), 1, 'a signature ahead of the class takes a core Range';
    dies-ok { e(Range.new) }, '... and not the class';
    is u((1..2).WHAT), 1, 'the type object of the core Range';
    dies-ok { u(Range) }, '... and not that of the class';
    ok m(1..2), '~~ in a sub ahead of the class';
    nok m(Range.new), '... does not match the class';
    is w(1..2) ~ w(Range.new), 'rangeother', 'when';
    is made().raku, '1..2', 'a call on the type';
    nok Range.new ~~ $core, 'the core type object, kept in a variable';
    ok Range.new ~~ Range, 'after the declaration it is the class';
    nok 1..2 ~~ Range, '... and not the core Range';
    is Range.new.own, 7, 'a method of the class';
    is &e.signature.gist, '(Range:D \a)', 'the signature shows the name as written';
}

{
    multi e(Date $a) { 1 }
    multi e($a) { 2 }
    my class Date { }
    is e(Date.new), 2, 'a multi candidate ahead of the class does not take it';
}

{
    my class K {
        has Range $.r is rw;
        method e(Range $a) { 1 }
        method made { Range.new(3, 4) }
    }
    my class Range { }
    is K.e(1..2), 1, 'a method ahead of the class';
    dies-ok { K.e(Range.new) }, '... does not take it';
    is K.made.raku, '3..4', 'a type in the body of a method';
    is K.new(r => 1..2).r.raku, '1..2', 'an attribute';
    dies-ok { K.new(r => Range.new) }, '... does not take the class';
    nok K.new.r === Range, '... nor starts as it';
}

{
    my role R { method e(Range $a) { 1 } }
    my class Range { }
    my class C does R { }
    is C.e(1..2), 1, 'a method of a role ahead of the class';
    dies-ok { C.e(Range.new) }, '... does not take it';
}

module M {
    sub e(Range $a) { 1 }
    class Range { }
    our sub core { e(1..2) }
    our sub own { e(Range.new) }
}
is M::core(), 1, 'a package that declares a class Range further on';
dies-ok { M::own() }, '... does not mean it ahead of the declaration';

{
    { my class Range { method x { 7 } }; sub e(Range $a) { $a.x }; is e(Range.new), 7, 'a nearer class declared ahead of the signature' }
    my class Range { }
}

{
    my class DateTime is DateTime { }
    ok DateTime.new(2020, 1, 1, 0, 0, 0) ~~ CORE::DateTime, 'a subclass of the type it hides is one of it';
}

{
    my class Range {...}
    sub e(Range $a) { 1 }
    my class Range { }
    is e(Range.new), 1, 'a stub declares the class for what follows';
}
