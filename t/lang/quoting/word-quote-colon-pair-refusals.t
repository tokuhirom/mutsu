use Test;

# Colon pairs in word quotes, repeated declarations and stray terms.
# Each row is a program and everything it prints, the errors included.

my @rows =
    ｢class A { has $.a = 1; method m { $!a } }; say A.m｣
        => ｢Cannot look up attributes in a A type object. Did you forget a '.new'?
  in method m at -e line 1
  in block <unit> at -e line 1

｣,
    ｢class H is Hash { }; say H.new.name｣
        => ｢element
｣,
    ｢class L is Array { }; say L.new.name; say L.new.default｣
        => ｢element
(Any)
｣,
    ｢say Hash.of｣
        => ｢(Mu)
｣,
    ｢my method f { 1 }; { my method f { 2 }; say 3 }｣
        => ｢3
｣,
    ｢class C { method x { }; my method x { }; say 1 }｣
        => ｢1
｣,
    ｢say 5.WALK("Str").elems; say Int.WALK(:name<Str>).elems｣
        => ｢2
2
｣,
    ｢say Int.WALK("nosuch").elems｣
        => ｢0
｣,
    ｢say «a:b'c-d»｣
        => ｢(a b'c-d => True)
｣,
    ｢say «:b'c-d»｣
        => ｢b'c-d => True
｣,
    ｢say «a:b»｣
        => ｢(a b => True)
｣,
    ｢say «:a:b»｣
        => ｢(a => True b => True)
｣,
    ｢say «a :b c»｣
        => ｢(a b => True c)
｣,
    ｢say «a:b<c>»｣
        => ｢(a b => c)
｣,
    ｢say «:!b»｣
        => ｢b => False
｣,
    ｢say «a:!b»｣
        => ｢(a b => False)
｣,
    ｢say «:»｣
        => ｢:
｣,
    ｢my $y = 3; say «a:$y»｣
        => ｢(a y => 3)
｣,
    ｢my $y = 3; say «:$y»｣
        => ｢y => 3
｣,
    ｢my $y = 3; say «{$y}:a»｣
        => ｢(3 a => True)
｣,
    ｢say 1._5｣
        => ｢No such method '_5' for invocant of type 'Int'
  in block <unit> at -e line 1

｣,
    ｢class A { has $a = 1; method m { $a } }; class B is A { }; say B.new.m; say B.m｣
        => ｢1
Cannot look up attributes in a B type object. Did you forget a '.new'?
  in method m at -e line 1
  in block <unit> at -e line 1

｣,
    ｢say 1٣; ｣
        => ｢13
｣,
    ｢say «a: {3}»｣
        => ｢(a: 3)
｣,
    ｢say «a:b[3]»｣
        => ｢(a b => [3])
｣,
    ｢say «a:3b»｣
        => ｢(a b => 3)
｣,
    ｢say «a:3»｣
        => ｢a:3
｣,
    ｢say «a:it's»｣
        => ｢(a it's => True)
｣,
    ｢say «x:b'c»｣
        => ｢(x b'c => True)
｣,
    ｢say «x:b' c'»｣
        => ｢(x b => True  c)
｣,
    ｢say «x b'c d'e»｣
        => ｢(x b c d e)
｣,
    ｢say "a:!"; say "a:{3}"｣
        => ｢a:!
a:3
｣,
;

# Programs refused at compile time, with the message.
my @refused =
    ｢my method f { }; my method f { }｣
        => ｢Redeclaration of method 'f'.｣,
    ｢class C { my submethod x { }; my submethod x { } }｣
        => ｢Redeclaration of method 'x'.｣,
    ｢class C { my method x { }; my method x { } }｣
        => ｢Redeclaration of method 'x'.｣,
    ｢class C { submethod x { }; submethod x { } }｣
        => ｢Package 'C' already has a submethod 'x' (did you mean to declare a multi method?)｣,
    ｢my submethod f { }; my submethod f { }｣
        => ｢Redeclaration of method 'f'.｣,
    ｢my method f { }; our method f { }｣
        => ｢Redeclaration of method 'f'.｣,
    ｢say «:!»｣
        => ｢Malformed False pair; expected identifier｣,
    ｢say « :! a »｣
        => ｢Malformed False pair; expected identifier｣,
    ｢my $y = 3; say «a:{$y}»｣
        => ｢Not allowed to create a block with a colon prefix｣,
    ｢say -2⟨3⟩｣
        => ｢Bogus postfix｣,
    ｢say 2⟨3⟩｣
        => ｢Bogus postfix｣,
    ｢my $x = 3; say $x⟨3⟩｣
        => ｢Bogus postfix｣,
    ｢say 1.0__1｣
        => ｢Confused｣,
    ｢say 1__1｣
        => ｢Only isolated underscores are allowed inside numbers｣,
    ｢say 1_000__1｣
        => ｢Only isolated underscores are allowed inside numbers｣,
    ｢say 1.0_｣
        => ｢Confused｣,
    ｢say 1_.5｣
        => ｢Confused｣,
    ｢say 0x1__1｣
        => ｢Only isolated underscores are allowed inside numbers｣,
    ｢say 1e1__1｣
        => ｢Confused｣,
    ｢say 3∞｣
        => ｢Bogus postfix｣,
    ｢say "a"⟨3⟩｣
        => ｢Bogus postfix｣,
    ｢say «a:!»｣
        => ｢Malformed False pair; expected identifier｣,
    ｢say «a:! b»｣
        => ｢Malformed False pair; expected identifier｣,
    ｢say «:!1»｣
        => ｢Malformed False pair; expected identifier｣,
    ｢say «a:!1»｣
        => ｢Malformed False pair; expected identifier｣,
    ｢say «:!{3}»｣
        => ｢Malformed False pair; expected identifier｣,
    ｢say «a :!$x»｣
        => ｢Malformed False pair; expected identifier｣,
    ｢say «:{3}»｣
        => ｢Not allowed to create a block with a colon prefix｣,
    ｢say «a:{3}b»｣
        => ｢Not allowed to create a block with a colon prefix｣,
    ｢say «a::{3}»｣
        => ｢Not allowed to create a block with a colon prefix｣,
    ｢say «$_:{3}»｣
        => ｢Not allowed to create a block with a colon prefix｣,
    ｢say «{1}:{3}»｣
        => ｢Not allowed to create a block with a colon prefix｣,
    ｢say «1:{3}»｣
        => ｢Not allowed to create a block with a colon prefix｣,
    ｢say «http:{3}»｣
        => ｢Not allowed to create a block with a colon prefix｣,
    ｢say <<a:!>>｣
        => ｢Malformed False pair; expected identifier｣,
    ｢say qqww/a:!/｣
        => ｢Malformed False pair; expected identifier｣,
    ｢say qqww/a:{3}/｣
        => ｢Not allowed to create a block with a colon prefix｣,
    ｢my %h = a => 1; say %h«a:!»｣
        => ｢Malformed False pair; expected identifier｣,
;

plan +@rows + @refused;

for @rows {
    my $proc = run $*EXECUTABLE, '-e', .key, :merge;
    is $proc.out.slurp(:close), .value, .key;
}

for @refused {
    my $proc = run $*EXECUTABLE, '-e', .key, :merge;
    ok $proc.out.slurp(:close).contains(.value), "refused: {.key}";
}
