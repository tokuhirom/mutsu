use Test;

# The return type a pointy block declares holds for each value that `.map`,
# `.grep`, `.first` and `.sort` get from it (#25327).

plan 24;

sub refused(&code, Str $text) {
    try code();
    $! ~~ X::TypeCheck::Return ?? $!.message !! "no refusal, wanted $text"
}

my @a = 1, 2, 3;

is refused({ @a.map(-> $x --> Str { $x }).eager }, "map"),
    'Type check failed for return value; expected Str but got Int (1)', '.map checks';
is refused({ (map -> $x --> Str { $x }, @a).eager }, "map"),
    'Type check failed for return value; expected Str but got Int (1)', 'the sub form checks';
is-deeply @a.map(-> $x --> Int { $x + 1 }).List, (2, 3, 4), 'a value of the type passes';
is-deeply @a.map(-> $x --> Str() { $x }).List, ("1", "2", "3"), 'a coercion type coerces';
is-deeply @a.map(-> $x --> 7 { $x }).List, (7, 7, 7), 'a literal replaces the value';
is-deeply @a.map(-> $x --> Int { next if $x == 2; $x }).List, (1, 3), 'next still skips';
is-deeply @a.map(-> $x --> Int { last if $x == 2; $x }).List, (1,), 'last still ends';
is refused({ @a.kv.map(-> $k, $v --> Str { $v }).eager }, "kv"),
    'Type check failed for return value; expected Str but got Int (1)', 'two parameters';

is refused({ @a.grep(-> $x --> Str { $x }).eager }, "grep"),
    'Type check failed for return value; expected Str but got Int (1)', '.grep checks';
is-deeply @a.grep(-> $x --> Bool { $x > 1 }).List, (2, 3), '.grep with a fitting type';
is-deeply @a.grep(-> $x --> True { $x > 1 }).List, (1, 2, 3), '.grep with a literal';

is refused({ @a.first(-> $x --> Str { $x }) }, "first"),
    'Type check failed for return value; expected Str but got Int (1)', '.first checks';
is refused({ @a.first(-> $x --> Str { $x }, :end) }, "first :end"),
    'Type check failed for return value; expected Str but got Int (3)', '.first(:end) checks';
is @a.first(-> $x --> True { $x > 1 }), 1, '.first with a literal';
is @a.first(-> $x --> Bool { $x > 1 }), 2, '.first with a fitting type';

ok refused({ @a.sort(-> $x, $y --> Str { $x <=> $y }).eager }, "sort")
    .starts-with('Type check failed for return value; expected Str but got Order (Order::'),
    '.sort checks a comparator';
is-deeply @a.sort(-> $x, $y --> Order { $y <=> $x }).List, (3, 2, 1), '.sort with a fitting type';
is refused({ @a.sort(-> $x --> Str { $x }).eager }, "sort key"),
    'Type check failed for return value; expected Str but got Int (1)', '.sort checks a key';

# The message shows the value by its `.raku`.
sub shown(Mu $value) {
    my $code = sub (--> IO::Path) { $value };
    refused($code, "IO::Path").subst(/^ .* 'but got '/)
}
is shown(True), 'Bool (Bool::True)', 'a Bool';
is shown((a => 1)), 'Pair (:a(1))', 'a Pair';
is shown(1..3), 'Range (1..3)', 'a Range';
is shown(1+2i), 'Complex (<1+2i>)', 'a Complex';
is shown("a\nb"), 'Str ("a\nb")', 'a string with a newline';
is shown("a" x 100), 'Str ("aaaaaaaaaaaaaaaaaaa...)', 'a long string';
