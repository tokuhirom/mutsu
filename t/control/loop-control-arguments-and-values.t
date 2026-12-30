use Test;
use MONKEY-SEE-NO-EVAL;

# The arguments of last, next and redo
# Each program is run by EVAL; its output, or the first line of its error, is compared.

plan 61;

sub shows(Str $code, Str $expected) {
    my $got = '';
    {
        my $*OUT = class {
            method print(*@a) { $got ~= @a.join; True }
            method say(*@a) { $got ~= @a.map(*.gist).join ~ "\n"; True }
            method flush { True }
        }
        try EVAL $code;
        $got ~= 'ERR ' ~ $!.message.lines[0] if $!;
    }
    is $got, $expected, $code.trim;
}

shows Q«for 1..3 { last Nil if $_ == 2; say $_ }»,
    "ERR Calling last(Nil) will never work with any of these multi signatures:";
shows Q«for 1..3 { last(5) if $_ == 2; say $_ }»,
    "ERR Calling last(Int) will never work with any of these multi signatures:";
shows Q«for 1..1 { try { next 1.5 }; say $!.message }»,
    "ERR Calling next(Rat) will never work with any of these multi signatures:";
shows Q«for 1..1 { my @a = 1,2; try { last @a }; say $!.message }»,
    "ERR Calling last(Positional) will never work with any of these multi signatures:";
shows Q«for 1..1 { my %a = a => 1; try { last %a }; say $!.message }»,
    "ERR Calling last(Associative) will never work with any of these multi signatures:";
shows Q«for 1..1 { try { last "a" }; say $!.^name, " ", ($! // "none").Str.lines[0].comb(/caller .* ")"/) }; say "after"»,
    "ERR Calling last(Str) will never work with any of these multi signatures:";
shows Q«for 1..1 { try { last 1.5 }; say $!.^name, " ", ($! // "none").Str.lines[0].comb(/caller .* ")"/) }; say "after"»,
    "ERR Calling last(Rat) will never work with any of these multi signatures:";
shows Q«for 1..1 { try { next "a" }; say $!.^name, " ", ($! // "none").Str.lines[0].comb(/caller .* ")"/) }; say "after"»,
    "ERR Calling next(Str) will never work with any of these multi signatures:";
shows Q«for 1..1 { try { redo 5 }; say $!.^name, " ", ($! // "none").Str.lines[0].comb(/caller .* ")"/) }; say "after"»,
    "ERR Calling redo(Int) will never work with any of these multi signatures:";
shows Q«for 1..1 { try { last Mu }; say $!.^name, " ", ($! // "none").Str.lines[0].comb(/caller .* ")"/) }; say "after"»,
    "X::Multi::NoMatch (caller last(Mu:U))\nafter\n";
shows Q«for 1..1 { try { last Any }; say $!.^name, " ", ($! // "none").Str.lines[0].comb(/caller .* ")"/) }; say "after"»,
    "X::Multi::NoMatch (caller last(Any:U))\nafter\n";
shows Q«for 1..1 { try { last Int }; say $!.^name, " ", ($! // "none").Str.lines[0].comb(/caller .* ")"/) }; say "after"»,
    "ERR Calling last(Int) will never work with any of these multi signatures:";
shows Q«for 1..1 { try { last Label }; say $!.^name, " ", ($! // "none").Str.lines[0].comb(/caller .* ")"/) }; say "after"»,
    "X::Multi::NoMatch (caller last(Label:U))\nafter\n";
shows Q«for 1..1 { try { last {a => 1} }; say $!.^name, " ", ($! // "none").Str.lines[0].comb(/caller .* ")"/) }; say "after"»,
    "X::Multi::NoMatch (caller last(Hash:D))\nafter\n";
shows Q«for 1..1 { try { last :a }; say $!.^name, " ", ($! // "none").Str.lines[0].comb(/caller .* ")"/) }; say "after"»,
    "X::Multi::NoMatch (caller last(:a))\nafter\n";
shows Q«for 1..1 { try { last a => 1 }; say $!.^name, " ", ($! // "none").Str.lines[0].comb(/caller .* ")"/) }; say "after"»,
    "X::Multi::NoMatch (caller last(:a(Int)))\nafter\n";
shows Q«for 1..1 { try { last 5, 6 }; say $!.^name, " ", ($! // "none").Str.lines[0].comb(/caller .* ")"/) }; say "after"»,
    "ERR Calling last(Int, Int) will never work with signature of the proto (\$?, *\%)";
shows Q«last Nil»,
    "ERR Calling last(Nil) will never work with any of these multi signatures:";
shows Q«for 1..1 { try { last(True) }; say $!.^name, " ", ($! // "none").Str.lines[0].comb(/caller .* ")"/) }; say "after"»,
    "X::Multi::NoMatch (caller last(Bool:D))\nafter\n";
shows Q«for 1..1 { try { last Cool }; say $!.^name, " ", ($! // "none").Str.lines[0].comb(/caller .* ")"/) }; say "after"»,
    "ERR Calling last(Cool) will never work with any of these multi signatures:";
shows Q«for 1..1 { try { last Junction }; say $!.^name, " ", ($! // "none").Str.lines[0].comb(/caller .* ")"/) }; say "after"»,
    "X::Multi::NoMatch (caller last(Junction:U))\nafter\n";
shows Q«class Foo { }; for 1..1 { try { last Foo }; say $!.^name, " ", ($! // "none").Str.lines[0].comb(/caller .* ")"/) }; say "after"»,
    "ERR Calling last(Foo) will never work with any of these multi signatures:";
shows Q«my $b = 1; for 1..1 { try { last "a$b" }; say $!.^name, " ", ($! // "none").Str.lines[0].comb(/caller .* ")"/) }; say "after"»,
    "ERR Calling last(Str) will never work with any of these multi signatures:";
shows Q«for 1..1 { try { last foo }; say $!.^name, " ", ($! // "none").Str.lines[0].comb(/caller .* ")"/) }; say "after"»,
    "ERR Undeclared routine:";
shows Q«for 1..1 { try { last now }; say $!.^name, " ", ($! // "none").Str.lines[0].comb(/caller .* ")"/) }; say "after"»,
    "X::Multi::NoMatch (caller last(Instant:D))\nafter\n";
shows Q«enum E <aa bb>; for 1..1 { try { last aa }; say $!.^name, " ", ($! // "none").Str.lines[0].comb(/caller .* ")"/) }; say "after"»,
    "X::Multi::NoMatch (caller last(E:D))\nafter\n";
shows Q«constant K = 5; for 1..1 { try { last K }; say $!.^name, " ", ($! // "none").Str.lines[0].comb(/caller .* ")"/) }; say "after"»,
    "X::Multi::NoMatch (caller last(Int:D))\nafter\n";
shows Q«constant kk = 5; for 1..1 { try { last kk }; say $!.^name, " ", ($! // "none").Str.lines[0].comb(/caller .* ")"/) }; say "after"»,
    "X::Multi::NoMatch (caller last(Int:D))\nafter\n";
shows Q«for 1..1 { try { last <a b> }; say $!.^name, " ", ($! // "none").Str.lines[0].comb(/caller .* ")"/) }; say "after"»,
    "X::Multi::NoMatch (caller last(List:D))\nafter\n";
shows Q«for 1..1 { try { last <a> }; say $!.^name, " ", ($! // "none").Str.lines[0].comb(/caller .* ")"/) }; say "after"»,
    "X::Multi::NoMatch (caller last(Str:D))\nafter\n";
shows Q«A: for 1..2 { for 1..2 { next A, 5 }; say "in" }; say "x"»,
    "ERR Too many positionals passed; expected 0 or 1 arguments but got 2";
shows Q«my $x = 1; for 1..1 { try { last $x, 5 }; say $!.^name, " ", ($! // "none").Str.lines[0].comb(/caller .* ")"/) }; say "after"»,
    "X::AdHoc ()\nafter\n";
shows Q«my $x = 1; for 1..1 { try { last $x, 5 }; say $!.^name; say $!.message }»,
    "X::AdHoc\nToo many positionals passed; expected 0 or 1 arguments but got 2\n";
shows Q«for 1..1 { try { last(1, 2) }; say $!.^name, " ", ($! // "none").Str.lines[0].comb(/caller .* ")"/) }; say "after"»,
    "ERR Calling last(Int, Int) will never work with signature of the proto (\$?, *\%)";
shows Q«for 1..1 { try { last 1, 2, 3 }; say $!.^name, " ", ($! // "none").Str.lines[0].comb(/caller .* ")"/) }; say "after"»,
    "ERR Calling last(Int, Int, Int) will never work with signature of the proto (\$?, *\%)";
shows Q«for 1..1 { try { last Nil, 5 }; say $!.^name, " ", ($! // "none").Str.lines[0].comb(/caller .* ")"/) }; say "after"»,
    "ERR Calling last(Nil, Int) will never work with signature of the proto (\$?, *\%)";
shows Q«for 1..1 { try { last Nil or 5 }; say $!.^name, " ", ($! // "none").Str.lines[0].comb(/caller .* ")"/) }; say "after"»,
    "ERR Calling last(Nil) will never work with any of these multi signatures:";
shows Q«for 1..1 { try { last () }; say $!.^name, " ", ($! // "none").Str.lines[0].comb(/caller .* ")"/) }; say "after"»,
    "X::Multi::NoMatch (caller last(List:D))\nafter\n";
shows Q«for 1..1 { try { last {;} }; say $!.^name, " ", ($! // "none").Str.lines[0].comb(/caller .* ")"/) }; say "after"»,
    "X::Multi::NoMatch (caller last(Block:D))\nafter\n";
shows Q«for 1..1 { try { last -> { } }; say $!.^name, " ", ($! // "none").Str.lines[0].comb(/caller .* ")"/) }; say "after"»,
    "X::Multi::NoMatch (caller last(Block:D))\nafter\n";
shows Q«for 1..1 { try { last sub { } }; say $!.^name, " ", ($! // "none").Str.lines[0].comb(/caller .* ")"/) }; say "after"»,
    "X::Multi::NoMatch (caller last(Sub:D))\nafter\n";
shows Q«for 1..1 { try { last /a/ }; say $!.^name, " ", ($! // "none").Str.lines[0].comb(/caller .* ")"/) }; say "after"»,
    "X::Multi::NoMatch (caller last(Regex:D))\nafter\n";
shows Q«for 1..1 { try { last * }; say $!.^name, " ", ($! // "none").Str.lines[0].comb(/caller .* ")"/) }; say "after"»,
    "X::Multi::NoMatch (caller last(Whatever:D))\nafter\n";
shows Q«for 1..1 { try { last IO }; say $!.^name, " ", ($! // "none").Str.lines[0].comb(/caller .* ")"/) }; say "after"»,
    "ERR Calling last(IO) will never work with any of these multi signatures:";
shows Q«for 1..1 { try { last Str }; say $!.^name, " ", ($! // "none").Str.lines[0].comb(/caller .* ")"/) }; say "after"»,
    "ERR Calling last(Str) will never work with any of these multi signatures:";
shows Q«for 1..1 { try { last Array }; say $!.^name, " ", ($! // "none").Str.lines[0].comb(/caller .* ")"/) }; say "after"»,
    "ERR Calling last(Array) will never work with any of these multi signatures:";
shows Q«for 1..1 { try { last Failure }; say $!.^name, " ", ($! // "none").Str.lines[0].comb(/caller .* ")"/) }; say "after"»,
    "ERR Calling last(Failure) will never work with any of these multi signatures:";
shows Q«for 1..1 { try { last Bool }; say $!.^name, " ", ($! // "none").Str.lines[0].comb(/caller .* ")"/) }; say "after"»,
    "ERR Calling last(Bool) will never work with any of these multi signatures:";
shows Q«for 1..1 { try { last ^3 }; say $!.^name, " ", ($! // "none").Str.lines[0].comb(/caller .* ")"/) }; say "after"»,
    "X::Multi::NoMatch (caller last(Range:D))\nafter\n";
shows Q«for 1..1 { try { last .foo }; say $!.^name, " ", ($! // "none").Str.lines[0].comb(/caller .* ")"/) }; say "after"»,
    "X::Method::NotFound ()\nafter\n";
shows Q«for 1..1 { try { last .so }; say $!.^name, " ", ($! // "none").Str.lines[0].comb(/caller .* ")"/) }; say "after"»,
    "X::Multi::NoMatch (caller last(Bool:D))\nafter\n";
shows Q«for 1..1 { try { last self }; say $!.^name, " ", ($! // "none").Str.lines[0].comb(/caller .* ")"/) }; say "after"»,
    "ERR 'self' used where no object is available";
shows Q«for 1..1 { try { last Int:D }; say $!.^name, " ", ($! // "none").Str.lines[0].comb(/caller .* ")"/) }; say "after"»,
    "X::Multi::NoMatch (caller last(Int:D:U))\nafter\n";
shows Q«for 1..1 { try { last Int.new }; say $!.^name, " ", ($! // "none").Str.lines[0].comb(/caller .* ")"/) }; say "after"»,
    "X::Multi::NoMatch (caller last(Int:D))\nafter\n";
shows Q«for 1..1 { try { last Array[Int] }; say $!.^name, " ", ($! // "none").Str.lines[0].comb(/caller .* ")"/) }; say "after"»,
    "X::Multi::NoMatch (caller last(Array[Int]:U))\nafter\n";
shows Q«for 1..1 { my Int $i = 5; last $i }»,
    "ERR Calling last(Int) will never work with any of these multi signatures:";
shows Q«for 1..1 { my Str @i = "a"; last @i }»,
    "ERR Calling last(Positional[Str]) will never work with any of these multi signatures:";
shows Q«sub f(Int $n) { for 1..1 { last $n } }; f(3)»,
    "ERR Calling last(Int) will never work with any of these multi signatures:";
shows Q«next Nil for 1..1»,
    "ERR Calling next(Nil) will never work with any of these multi signatures:";
shows Q«(1..3).map: { last Nil }»,
    "ERR Calling last(Nil) will never work with any of these multi signatures:";
shows Q«loop { last Nil }»,
    "ERR Calling last(Nil) will never work with any of these multi signatures:";
