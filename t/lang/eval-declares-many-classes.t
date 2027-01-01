use Test;
use MONKEY-SEE-NO-EVAL;

plan 21;

# Classes an EVAL declares stay with the caller, one EVAL after the other, and
# an EVAL sees what the ones before it declared (#25836).

{
    my @types = (^20).map: -> $i {
        EVAL "class Many$i \{ has \$.a; method m \{ $i \} \}; Many$i"
    };
    is @types.map({ .new.m }).join(','), (^20).join(','), 'each class has its own method';
    is @types.map({ .new(a => 3).a }).unique, '3', '... and its accessor';
    is EVAL('Many3.m + Many17.m'), 20, 'a later EVAL names them';
    is EVAL('Many3.^methods(:local)».name.sort.join(",")'), @types[3].^methods(:local)».name.sort.join(','),
        '... with the same methods';
    is EVAL('class Many20 is Many5 { method n { self.m + 1 } }; Many20.n'), 6, '... and inherits from one';
}

# What an EVAL declares lexically ends with it.
{
    is EVAL('my class Lex { method m { 4 } }; Lex.m'), 4, 'a lexical class';
    dies-ok { EVAL 'Lex.m' }, '... ends with its EVAL';
    is EVAL('my class Lex { method m { 5 } }; Lex.m'), 5, '... and its name is free again';
    is EVAL('my subset Evn of Int where * %% 2; 3 ~~ Evn'), False, 'a lexical subset';
    dies-ok { EVAL '3 ~~ Evn' }, '... ends with its EVAL';
}

# A class whose declaration fails is gone.
{
    dies-ok { EVAL 'class Failing { has Undeclared-Type $.x }' }, 'a failing declaration';
    is EVAL('class Failing { method m { 9 } }; Failing.m'), 9, '... leaves the name free';
}

# A role used as a class in the caller and in an EVAL.
{
    role Pun { method m { 7 } }
    is Pun.new.m, 7, 'a punned role';
    is EVAL('Pun.new.m'), 7, '... in an EVAL';
    is EVAL('class AfterPun { }; Pun.new.m'), 7, '... in an EVAL that declares a class';
    is Pun.new.m, 7, '... and in the caller afterwards';
}

# A class that did something before an EVAL still does it afterwards.
{
    class Kept { has $.v = 2; method m { $!v * 2 } }
    EVAL "class Between$_ \{ method m \{ \} \}" for ^5;
    is Kept.new.m, 4, 'a class of the caller keeps its methods';
    is Kept.new(v => 5).m, 10, '... and attributes';
}

# The names an EVAL's parser knows.
{
    is EVAL('class Known { }; 1'), 1, 'a class declared by one EVAL';
    is EVAL('Known ~~ Known ?? "type" !! "other"'), 'type', '... is a type name to the next';
    is EVAL('sub f(Known $x?) { $x.^name }; f()'), 'Known', '... and in a signature';
}
