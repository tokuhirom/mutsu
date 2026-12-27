use Test;

# Answers of built-in methods that differed from rakudo (#25128, #25031, #25096).

plan 8;

sub dies-saying(&code, Str $text, Str $what) {
    my $message = "(lived)";
    { code(); CATCH { default { $message = .message } } }
    ok $message.contains($text), $what or diag $message;
}

subtest 'an array or hash of Any or Mu shows its type' => {
    my Any @a = 1, 2;
    my Mu @m = 1, 2;
    my Any %h = a => 1;
    my Mu %o{Any};
    is @a.^name, 'Array[Any]', 'name of my Any @a';
    is @a.raku, 'Array[Any].new(1, 2)', '.raku of my Any @a';
    is @m.^name, 'Array[Mu]', 'name of my Mu @m';
    is %h.^name, 'Hash[Any]', 'name of my Any %h';
    is %o.raku, ':{}', '.raku of an empty my Mu %o{Any}';
    %o<a> = 1;
    is %o.raku, ':{:a(1)}', '.raku of my Mu %o{Any} with a pair';
    my @plain = 1, 2;
    is @plain.raku, '[1, 2]', 'an array without a type is not concerned';
}

subtest 'binding to an array or hash of Any checks its type' => {
    my Any @a = 1, 2;
    my Any %h;
    dies-saying { @a := [1] }, 'expected Positional[Any]', 'a plain array';
    dies-saying { %h := {a => 1} }, 'expected Associative[Any]', 'a plain hash';
    my Any @b = 3, 4;
    @a := @b;
    is @a[0], 3, 'an array of the same type binds';
}

subtest 'arguments that a type does not take' => {
    dies-saying { <42>.chomp(2) }, 'expected 1 argument but got 2', '.chomp of an allomorph';
    is <42>.chomp, '42', '.chomp of an allomorph without an argument';
    is "ab\n".chomp, 'ab', '.chomp of a Str';
    dies-saying { Duration.new(3).Rat(2) }, 'expected 1 argument but got 2', '.Rat of a Duration';
    is 0.5e0.Rat(0.1), 0.5, '.Rat of a Num takes an epsilon';
    dies-saying { 3.2.Rat(2, 3, 4) }, 'expected 1 or 2 arguments but got 4', '.Rat of a Rat';
    dies-saying { <42>.Date(2) }, 'expected 1 argument but got 2', '.Date of an allomorph';
}

subtest 'flat with levels' => {
    dies-saying { Blob.new(1).flat(2) }, 'Cannot resolve caller flat(Blob:D: Int:D)', 'a Blob';
    dies-saying { \(1).flat(2) }, 'Cannot resolve caller flat(Capture:D: Int:D)', 'a Capture';
    is Blob.new(1, 2).flat.elems, 2, 'a Blob without levels';
    is ((1, (2, (3, 4))),).flat(1).elems, 2, 'a List takes levels';
}

subtest 'the name of a container' => {
    my @plain;
    my @shaped[2];
    my int @native;
    my $native = @native;
    is @plain.name, '@plain', 'an array';
    is @shaped.name, 'element', 'a shaped array';
    dies-saying { $native.name }, "No such method 'name'", 'a native array';
    dies-saying { Map.new((a => 1)).name }, "No such method 'name'", 'a Map';
    is [1, 2].name, 'element', 'an array without a variable';
}

subtest 'numbers of values that are none' => {
    dies-saying { /a/.Int }, 'Cannot resolve caller Int(Regex:D', 'a Regex';
    dies-saying { Promise.new.Int }, 'Cannot resolve caller Int(Promise:D', 'a Promise';
    dies-saying { [1, 2].ASSIGN-POS(*-1, 3) }, 'Cannot resolve caller Int(WhateverCode:D',
        'ASSIGN-POS with *-1';
}

subtest 'a type object of a derived list class' => {
    my class L is List { }
    dies-saying { L.join }, 'join', '.join needs an instance';
}

subtest 'other answers' => {
    isa-ok <42>.new(2, "2"), IntStr, '.new of an allomorph';
    is <42>.new(2, "2").Str, '2', 'with the text it was given';
    dies-saying { (1..3).uniparse }, 'Unrecognized character name [1 2 3]', '.uniparse of a Range';
}
