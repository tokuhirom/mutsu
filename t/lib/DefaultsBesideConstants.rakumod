unit module DefaultsBesideConstants;
module Imports { use DefaultsBesideConstantsTerm;
    our sub sb { KV }
    class In { our sub h { KV }; method g { KV }; our sub o { (1,).map({ KV }).join };
        our sub own { my enum E (KV => 9); +KV } }
    class Has { our enum G (KV => 11); our sub h { +KV } }
}
module Nearer { constant KV = 3;
    our $package = (-> \KV { S/x/{KV}/ given "axb" }(61));
    our $made = do { my \KV = 62; ("a" ~~ /a { make KV }/).made };
    class M {
        has $.subst = (-> \KV { S/x/{KV}/ given "axb" }(56));
        has $.match = do { my \KV := 57; ("a" ~~ /a { make KV }/).made };
        has $.plain = -> \KV { KV }(58);
        has $.import = do { use DefaultsBesideConstantsTerm; gather { take KV }.join };
        has $.sigilless = do { my \KV = 59; (1, 2).map({ KV + $_ }).join(",") };
        has $.constant = do { constant KV = 60; (1, 2).map({ KV + $_ }).join(",") };
        has $.sub = sub (\KV) { (-> { KV })() }(63);
        has $.package = (-> { KV })();
        method m { (-> \KV { S/x/{KV}/ given "axb" }(56)) }
    }
    role R { has $.subst = (-> \KV { S/x/{KV}/ given "axb" }(66)) }
    class C does R {}
}
module Objects { constant KV = [4];
    class M { has $.j = KV; has $.k = (-> { KV })(); has @.l = (1,).map({ KV }) }
    class Child is M {}
    role R { has $.j = KV; has $.k = (-> { KV })() }
    class C does R {}
    our @loop;
    for 1..2 -> \KV { my class P { has $.j = KV; has $.k = (-> { KV })() }; @loop.push: P.new }
    { constant KV = [6]; class N { has $.j = KV; has $.k = (-> { KV })() } }
    our sub f(\KV) { my class Q { has $.j = KV; has $.k = (-> { KV })() }; Q.new }
}
module Sigilless { my \KV = [3]; class M { has $.j = KV; has $.k = (-> { KV })() } }
