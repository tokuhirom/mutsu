use Test;

# A class is one type however often its declaration is reached, but the
# variables of its body, `my $.x` among them, start anew each time (#24374).

plan 11;

{
    my @seen;
    for 1..2 {
        my class B { my $.attr = 3 }
        @seen.push: B.attr;
        B.attr = 7;
    }
    is @seen, (3, 3), 'an initialized class attribute of a class in a loop';
}

{
    my @seen;
    for 1..2 {
        my class B { my Int $.attr }
        @seen.push: B.attr.defined;
        B.attr = 7;
    }
    is @seen, (False, False), 'one with no initializer';
}

{
    my @seen;
    for 1..2 {
        my class B { my @.list = 1, 2; my %.map }
        @seen.push: B.list.elems, B.map.elems;
        B.list.push: 3;
        B.map<a> = 1;
    }
    is @seen, (2, 0, 2, 0), 'arrays and hashes';
}

{
    my @seen;
    for 1..2 {
        my class B { our $.with = 3; our $.without }
        @seen.push: B.with, B.without.defined;
        B.with = 7;
        B.without = 7;
    }
    is @seen, (3, False, 3, True), 'an `our` one runs its initializer and nothing else';
}

{
    my @seen;
    for 1..2 -> $i {
        my class B { my $z = $i * 10; my $.attr = $z + 1 }
        @seen.push: B.attr;
    }
    is @seen, (11, 21), 'the initializer reads the variables of this round';
}

{
    sub f { my class B { my $.attr = 3 }; B }
    my $a = f;
    my $b = f;
    ok $a === $b, 'a class in a sub is one type';
    $a.attr = 9;
    is $b.attr, 9, '... with one class attribute';
    f;
    is $a.attr, 3, '... which the next call starts anew';
}

{
    my @seen;
    for 1..2 {
        my class Counted { my $.n = 0; method new { $.n++; self.bless } }
        Counted.new;
        Counted.new;
        @seen.push: Counted.n;
    }
    is @seen, (2, 2), 'a method that counts in one';
}

{
    my @seen;
    for 1..2 {
        my class L { my $x = 10; method lexical { $x++ } }
        $L::x = 5;
        @seen.push: L.lexical, L.lexical, $L::x;
    }
    is @seen, (10, 11, 5, 10, 11, 5),
        'a package variable of the same name is not the variable of the body';
}

{
    my @seen;
    for 1..2 {
        my class L { my &code = { 1 }; &code = { 2 }; my @a = 1; @a.push: 2; method m { code() + @a } }
        @seen.push: L.m;
    }
    is @seen, (4, 4), 'variables that the body assigns again';
}
