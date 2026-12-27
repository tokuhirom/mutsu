use v6;
use Test;

# Core methods refuse an argument that no candidate takes, also on an enum
# value, a type object, a date and a path (#25096).

plan 9;

sub refused(Str $code, $wording, Str $what = $code) {
    my $message = '';
    {
        my $answer = EVAL $code;
        $answer.sink;
        CATCH { default { $message = .message } }
    }
    like $message, $wording, $what;
}

subtest 'an enum value' => {
    plan 14;
    for <contains index samecase log chomp starts-with fmt atan2> -> $name {
        refused "Less.{$name}(*-1)", /'Cannot resolve caller ' $name '(Order:D: WhateverCode:D)'/;
    }
    refused 'Less.unimatch(-1)', /'unimatch(Order:D: Int:D)'/;
    refused 'Less.unpolar(*-1)', /'$angle'/;
    refused 'Less.round(*-1)', /'Impossible coercion'/;
    refused 'Less.chop(*-1)', /'Cannot resolve caller Int(WhateverCode:D: )'/;
    refused 'Less.roots(*-1)', /'$n'/;
    is Less.contains('es'), True, 'a text is still looked for';
}

subtest 'a type object' => {
    plan 11;
    refused 'Int.combinations("l")', /'Cannot convert string to number'/;
    refused 'Str.combinations("l")', /'Cannot convert string to number'/;
    refused 'Int.combinations(*-1)', /'Cannot resolve caller Int(WhateverCode:D: )'/;
    refused 'Int.fmt(*-1)', /'fmt(Int:U: WhateverCode:D)'/;
    refused 'Int.atan2(*-1)', /'atan2(Int:U: WhateverCode:D)'/;
    refused 'Int.roots(*-1)', /'$n'/;
    refused 'Str.uniprops("Lu")', /'uniprops(Str:U: Str:D)'/;
    refused 'Str.uniprops(2)', /'uniprops(Str:U: Int:D)'/;
    is-deeply Int.combinations(1).List, ((Int,),), 'a count is taken';
    my $warned = 0;
    my $match = do {
        CONTROL { when CX::Warn { $warned++; .resume } }
        Bool.match('o');
    }
    is-deeply ($match.defined, $warned), (False, 1), 'a type object is matched as the empty string';
    my class Named { method Str { 'abc' } }
    is Named.match('b'), 'b', 'unless its class has a text for it';
}

subtest 'dates' => {
    plan 12;
    refused 'Date.new(*-1)', /'new(Date:U: WhateverCode:D)'/;
    refused 'Date.new({ 1 })', /'new(Date:U: Block:D)'/;
    refused 'Date.new(2024, *-1, 3)', /'Cannot resolve caller Int(WhateverCode:D: )'/;
    refused 'Date.new(year => *-1)', /'Cannot resolve caller Int(WhateverCode:D: )'/;
    refused 'Date.new(<2024>)', /'Invalid Date string'/;
    refused 'DateTime.new(*-1)', /'new(DateTime:U: WhateverCode:D)'/;
    refused 'Date.new-from-daycount("5")', /'cannot unbox to a native integer: P6opaque, Str'/;
    refused 'Date.new-from-daycount(*-1)', /'cannot unbox to a native integer'/;
    refused 'Date.new(2024,2,29).later(*-1)', /'later(Date:D: WhateverCode:D)'/;
    refused 'Date.new(2024,2,29).earlier({ 1 })', /'earlier(Date:D: Block:D)'/;
    refused 'DateTime.new(2024).in-timezone(*-1)', /'$timezone'/;
    is Date.new(2024, 2, *), '2024-02-29', 'the last day of a month';
}

subtest 'an index and a level' => {
    plan 8;
    refused '(1,2).AT-POS(*-1)', /'Cannot resolve caller Int(WhateverCode:D: )'/;
    refused '[1,2].AT-POS(*-1)', /'Cannot resolve caller Int(WhateverCode:D: )'/;
    refused '().AT-POS({ 1 })', /'Cannot resolve caller Int(Block:D: )'/;
    refused '(1,2).tree("l")', /'Cannot convert string to number'/;
    is (1,2)[*-1], 2, 'a subscript counts from the end';
    my class Own is Array { method AT-POS($i) { 'own' } }
    is Own.new.AT-POS(*-1), 'own', 'a class takes what it likes';
    my $gone = <42>.AT-POS(-1);
    is $gone.exception.message, 'Index out of range. Is: -1, should be in 0..0', 'an allomorph is one item';
    is <42>.AT-POS(0), '42', 'and that item is itself';
}

subtest 'a Failure as a key' => {
    plan 4;
    refused '(1,"b").classify({ $_ - 1 })', /'Cannot convert string to number'/;
    refused '(1,"b").categorize({ $_ - 1 })', /'Cannot convert string to number'/;
    refused '(1,2).classify({ $_ == 2 ?? Failure.new("no") !! $_ })', /^no$/;
    is-deeply (1,2,3).classify(* %% 2){True}, [2], 'other keys are kept';
}

subtest 'paths' => {
    plan 8;
    refused '"a/b".IO.parent("1")', /'parent(IO::Path:D: Str:D)'/;
    refused '"a/b".IO.parent(*-1)', /'parent(IO::Path:D: WhateverCode:D)'/;
    refused '"a/b".IO.parent(-1)', /^'Depth of .parent out of range'/;
    refused '"a/b".IO.gist(2)', /'gist(IO::Path:D: Int:D)'/;
    refused '"a/b".IO.basename(2)', /'Too many positionals'/;
    refused '"5".IO.Int(2)', /'Cannot resolve caller Int(IO::Path:D: Int:D)'/;
    refused '"5".IO.Num(2)', /'Too many positionals'/;
    is 'a/b/c'.IO.parent(2), 'a', 'a depth is taken';
}

subtest 'a skipped object' => {
    plan 2;
    throws-like { Date.new(2024,1,1).skip('l').elems }, Exception, 'a count that is no number';
    is-deeply 5.skip(1).List, (), 'a count is taken';
}

subtest 'a type object as a number' => {
    plan 2;
    refused '(1,2).batch(Int)', /'batch(List:D: Int:U)'/;
    refused '"a/b".IO.parent(Int)', /'parent(IO::Path:D: Int:U)'/;
}

subtest 'the enums of a program' => {
    plan 2;
    my enum Fruit (pear => 'green');
    throws-like { pear.contains(*-1) }, X::Multi::NoMatch, 'with string values';
    is pear.contains('ree'), True, 'which still have their text';
}
