use Test;
use MONKEY-SEE-NO-EVAL;

# Where a sigilless or constant declaration ends before a loose operator.
# Each program is run by EVAL; its output, or the first line of its error, is compared.

plan 140;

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

shows Q«my $w = 1; my \z = $w and 5; say z»,
    "1\n";
shows Q«my \z = 0 or 5; say z»,
    "0\n";
shows Q«my \z = Int orelse 5; say z.raku»,
    "Int\n";
shows Q«my $w = 1; my \z := $w and 5; say z»,
    "1\n";
shows Q«my $w = 1; my Int \z = $w andthen 5; say z»,
    "1\n";
shows Q«constant zz = 1 and 5; say zz»,
    "1\n";
shows Q«my \z = 1, 2 and 5; say z.raku»,
    "(1, 2)\n";
shows Q«my \z = (1,2) ==> map(* + 1); say z.raku»,
    "(1, 2)\n";
shows Q«my \z = 0 or say "x"; say z»,
    "x\n0\n";
shows Q«my \z = 1 or die "x"; say z»,
    "1\n";
shows Q«my \z = 0 xor say "x"; say z»,
    "x\n0\n";
shows Q«my \z = Int notandthen say "x"; say z.raku»,
    "x\nInt\n";
shows Q«constant z = 0 or say "x"; say z»,
    "x\n0\n";
shows Q«constant $z = 0 or say "x"; say $z»,
    "x\n0\n";
shows Q«constant @z = 1,2 and say "x"; say @z.raku»,
    "x\n(1, 2)\n";
shows Q«constant %z = a => 1 and say "x"; say %z.raku»,
    "x\n:a(1)\n";
shows Q«constant Int z = 0 or say "x"; say z»,
    "ERR Missing initializer on constant declaration";
shows Q«our constant z = 0 or say "x"; say z»,
    "x\n0\n";
shows Q«my constant z = 0 or say "x"; say z»,
    "x\n0\n";
shows Q«constant z = 5 andthen say $_; say z»,
    "5\n5\n";
shows Q«my \z = 5 andthen say $_; say z»,
    "5\n5\n";
shows Q«my \z = 5 andthen say $_ if 1; say z»,
    "5\n5\n";
shows Q«my \z = 0 or say "y" for 1,2; say z.raku»,
    "y\ny\n0\n";
shows Q«say (my \z = 0 or 5); say z»,
    "5\n0\n";
shows Q«say (my \z = 5 and 6); say z»,
    "6\n5\n";
shows Q«if (my \z = 0) or 5 { say z }»,
    "0\n";
shows Q«if my \z = 0 or 5 { say "in"; say z }»,
    "in\n0\n";
shows Q«my \z = do { 0 or 5 }; say z»,
    "5\n";
shows Q«my \z = (0 or 5); say z»,
    "5\n";
shows Q«state \z = 0 or say "x"; say z»,
    "x\n0\n";
shows Q«constant z := 0 or say "x"; say z»,
    "x\n0\n";
shows Q«my \z = 1,2 X+ 3 and say "k"; say z.raku»,
    "k\n(4, 5).Seq\n";
shows Q«my @a = 3,1; my \z = @a ==> sort(); say z.raku»,
    "[3, 1]\n";
shows Q«constant z = (3,1) ==> sort(); say z.raku»,
    "(3, 1)\n";
shows Q«my \z .= new or 5; say z.raku»,
    "Mu.new\n";
shows Q«my Int \z .= new or say "x"; say z.raku»,
    "x\n0\n";
shows Q«sub f { my \z = 0 or return 7; z }; say f»,
    "7\n";
shows Q«sub f { my \z = 0 or 7 }; say f»,
    "7\n";
shows Q«sub f { constant z = 0 or 7 }; say f»,
    "7\n";
shows Q«my \z = my $y = 0 or 5; say z; say $y»,
    "0\n0\n";
shows Q«my \z = $_ and say "h" for 1,2; »,
    "h\nh\n";
shows Q«my \a = 1 and my \b = 2; say a, b»,
    "12\n";
shows Q«constant a = 1 and constant b = 2; say a, b»,
    "12\n";
shows Q«class A { constant z = 0 or 5; method m { z } }; say A.m»,
    "0\n";
shows Q«my ($x, \z) = 0, 0 or say "l"; say z»,
    "0\n";
shows Q«my \z = 0 or 5, 6; say z.raku»,
    "0\n";
shows Q«constant z = 0 or 5, 6; say z.raku»,
    "0\n";
shows Q«my \z = 0 for 1,2; say z»,
    "0\n";
shows Q«my $z = 0 or say "y" for 1,2; say $z»,
    "y\ny\n0\n";
shows Q«my \z = 0 or say "y" for 1,2; say z»,
    "y\ny\n0\n";
shows Q«{ my \z = 0 or say "y"; say z }»,
    "y\n0\n";
shows Q«sub f { my \z = 0 or say "y"; z + 1 }; say f»,
    "y\n1\n";
shows Q«for 1,2 { my \z = $_ and say "h"; say z }»,
    "h\n1\nh\n2\n";
shows Q«module M { our constant q is export = 0 or say "x"; }; import M; say q»,
    "x\n0\n";
shows Q«constant q = 4 and 5; say OUR::q»,
    "4\n";
shows Q«my \z = 5 or die; my \y = z and z + 1; say y»,
    "5\n";
shows Q«constant A = Int and 5; say A.raku; my A $x = 3; say $x»,
    "Int\n3\n";
shows Q«constant term:<♥> = 0 or 5; say ♥»,
    "0\n";
shows Q«constant infix:<plus> = &infix:<+> and 1; say &infix:<plus>(1,2)»,
    "ERR Undeclared routine:";
shows Q«constant $ = 0 or say "x"»,
    "x\n";
shows Q«constant &f = { 5 } and 6; say f()»,
    "5\n";
shows Q«constant L = 1,2,3 and 4; enum E (L); say E.enums»,
    "Map.new((1 => 0, 2 => 1, 3 => 2))\n";
shows Q«my \z = 5 and say z; say z»,
    "5\n5\n";
shows Q«my \z = 0 or say z + 1; say z»,
    "1\n0\n";
shows Q«my \z := my $q and 3; z = 5; say $q»,
    "5\n";
shows Q«my $v = 3; my \z = $v or 4; z = 7; say $v»,
    "7\n";
shows Q«my \z = 1; z and say "k"»,
    "k\n";
shows Q«state \z = 5 and say "x"; say z»,
    "x\n5\n";
shows Q«sub f { state \z = 5 and say "x"; z }; say f; say f»,
    "x\n5\nx\n5\n";
shows Q«my \z .= new andthen say "d"; say z»,
    "d\nMu.new\n";
shows Q«constant z .= new; say z»,
    "Mu.new\n";
shows Q«constant z .= new and say "d"; say z»,
    "d\nMu.new\n";
shows Q«my Int constant z .= new or say "d"; say z»,
    "d\n0\n";
shows Q«my \z = 1, my \y = 2 and 3; say z, y»,
    "(1 2)2\n";
shows Q«my \z = 1 X+ 2, 3 or 5; say z»,
    "(3 4)\n";
shows Q«my \z = 5 ==> say(); say z»,
    "5\n5\n";
shows Q«my \z = 5 and 6 ==> say(); say z»,
    "6\n5\n";
shows Q«my \z := 5 ==> say(); say z»,
    "5\n5\n";
shows Q«constant z = 5 ==> say(); say z»,
    "5\n5\n";
shows Q«constant z = 5 and 6 ==> say(); say z»,
    "6\n5\n";
shows Q«constant z = (5 and 6); say z»,
    "6\n";
shows Q«constant z = do 5 and 6; say z»,
    "6\n";
shows Q«constant z = 1 => 2 and 6; say z.raku»,
    "1 => 2\n";
shows Q«constant z = 1 ... 5 and 6; say z»,
    "(1 2 3 4 5)\n";
shows Q«constant z = 1, 3 ... 9 and 6; say z»,
    "(1 3 5 7 9)\n";
shows Q«constant z = qw<a b> and 6; say z»,
    "(a b)\n";
shows Q«my ($a, $b) = 1, 2; my \z = $a == 1 and $b == 2; say z»,
    "True\n";
shows Q«say do { my \z = 0 or 5 }»,
    "5\n";
shows Q«f(my \z = 0 or 5); sub f($x) { say $x }; say z»,
    "ERR Unable to parse expression in argument list; couldn't find final ')' (corresponding starter was at line 1)";
shows Q«say (constant z = 0 or 5); say z»,
    "5\n0\n";
shows Q«say (my Int \z = 3 and 5); say z»,
    "5\n3\n";
shows Q«use experimental :rakuast; say 'my \z = 0 or 5; say z'.AST.EVAL»,
    "0\nTrue\n";
shows Q«use experimental :rakuast; say 'constant z = 0 or 5; say z'.AST»,
    "RakuAST::StatementList.new(\n  RakuAST::Statement::Expression.new(\n    expression => RakuAST::ApplyInfix.new(\n      left  => RakuAST::VarDeclaration::Constant.new(\n        name        => \"z\",\n        initializer => RakuAST::Initializer::Assign.new(\n          RakuAST::IntLiteral.new(0)\n        )\n      ),\n      infix => RakuAST::Infix.new(\"or\"),\n      right => RakuAST::IntLiteral.new(5)\n    )\n  ),\n  RakuAST::Statement::Expression.new(\n    expression => RakuAST::Call::Name::WithoutParentheses.new(\n      name => RakuAST::Name.from-identifier(\"say\"),\n      args => RakuAST::ArgList.new(\n        RakuAST::Term::Name.new(\n          RakuAST::Name.from-identifier(\"z\")\n        )\n      )\n    )\n  )\n)\n";
shows Q«use experimental :rakuast; say 'my \z = 0 or 5; say z'.AST»,
    "RakuAST::StatementList.new(\n  RakuAST::Statement::Expression.new(\n    expression => RakuAST::ApplyInfix.new(\n      left  => RakuAST::VarDeclaration::Term.new(\n        name        => RakuAST::Name.from-identifier(\"z\"),\n        initializer => RakuAST::Initializer::Assign.new(\n          RakuAST::IntLiteral.new(0)\n        )\n      ),\n      infix => RakuAST::Infix.new(\"or\"),\n      right => RakuAST::IntLiteral.new(5)\n    )\n  ),\n  RakuAST::Statement::Expression.new(\n    expression => RakuAST::Call::Name::WithoutParentheses.new(\n      name => RakuAST::Name.from-identifier(\"say\"),\n      args => RakuAST::ArgList.new(\n        RakuAST::Term::Name.new(\n          RakuAST::Name.from-identifier(\"z\")\n        )\n      )\n    )\n  )\n)\n";
shows Q«use experimental :rakuast; say 'my \z = 5 ==> say()'.AST»,
    "RakuAST::StatementList.new(\n  RakuAST::Statement::Expression.new(\n    expression => RakuAST::ApplyListInfix.new(\n      infix    => RakuAST::Feed.new(\"==>\"),\n      operands => (\n        RakuAST::VarDeclaration::Term.new(\n          name        => RakuAST::Name.from-identifier(\"z\"),\n          initializer => RakuAST::Initializer::Assign.new(\n            RakuAST::IntLiteral.new(5)\n          )\n        ),\n        RakuAST::Call::Name.new(\n          name => RakuAST::Name.from-identifier(\"say\")\n        ),\n      )\n    )\n  )\n)\n";
shows Q«use experimental :rakuast; say 'constant $z = 5 and 6; $z'.AST.EVAL»,
    "5\n";
shows Q«use experimental :rakuast; say '{ my \z = 5 and 6; z }()'.AST.EVAL»,
    "5\n";
shows Q«my $z; my \z = 5 and $z = 6; say z, $z»,
    "56\n";
shows Q«loop (my \i = 0 or 5; ; ) { say i; last }»,
    "0\n";
shows Q«given my \z = 3 and 4 { .say; say z }»,
    "4\n3\n";
shows Q«while my \z = 3 and 4 { say z; last }»,
    "3\n";
shows Q«my \z = 0 or 5 if 1; say z»,
    "0\n";
shows Q«my \z = 1 and { say "b" }(); say z»,
    "b\n1\n";
shows Q«my \z = 1 X+ 2, 3; z or 5; say z»,
    "(3 4)\n";
shows Q«my $s := 1 X+ 2, 3; $s or 5; say $s»,
    "(3 4)\n";
shows Q«loop (my $i = 0 or 5; ; ) { say $i; last }»,
    "0\n";
shows Q«constant z = 0 or say "y" for 1,2; say z»,
    "y\ny\n0\n";
shows Q«constant z = 5 and say "x"; BEGIN say z»,
    "5\nx\n";
shows Q«BEGIN say "a"; constant z = 5 and say "x"; BEGIN say z; say "m"»,
    "a\n5\nx\nm\n";
shows Q«{ constant z = 5 and say "x"; BEGIN say z; say "m" }»,
    "5\nx\nm\n";
shows Q«sub f { constant z = 5 and say "x"; BEGIN say z; say "m" }; f»,
    "5\nx\nm\n";
shows Q«class C { constant z = 5 and say "x"; BEGIN say z; say "m" }»,
    "5\nx\nm\n";
shows Q«constant z = do { say "i"; 0 } or say "x"; say "m"; say z»,
    "i\nx\nm\n0\n";
shows Q«say "m"; constant z = do { say "i"; 0 } or say "x"; say z»,
    "i\nm\nx\n0\n";
shows Q«{ say "m"; constant z = do { say "i"; 0 } or say "x"; say z }»,
    "i\nm\nx\n0\n";
shows Q«say "m"; my constant z = do { say "i"; 0 } or say "x"; say z»,
    "i\nm\nx\n0\n";
shows Q«constant N = 3 and 5; my @a[N]; say @a.shape»,
    "(3)\n";
shows Q«my $s := (1,2).map(* + 1); $s or 5; say $s»,
    "(2 3)\n";
shows Q«my $s := (1,2).map(* + 1); $s || 5; say $s»,
    "(2 3)\n";
shows Q«my $s := (1,2,3).grep(* > 1); $s or 5; say $s»,
    "(2 3)\n";
shows Q«my $s := (1,2,3).grep(* > 1); my $q = 1; $s or $q; say $s»,
    "(2 3)\n";
shows Q«my $s := 1 Z+ 2, 3; $s or 5; say $s»,
    "(3)\n";
shows Q«sub f { my $s := (1,2).map({ .say; $_ }); $s or 5; Nil }; f»,
    "1\n";
shows Q«my $z = $_ and say "h" for 1,2; say $z»,
    "h\nh\n2\n";
shows Q«my \z = $_ and say "h" for 1,2; say z»,
    "h\nh\n2\n";
shows Q«my @z = $_, 3 and say "h" for 1,2; say @z»,
    "h\nh\n[2 3]\n";
shows Q«constant z = 4 and say "h$_" for 1,2; say z»,
    "h1\nh2\n4\n";
shows Q«constant z = 4 and die "x"»,
    "ERR x";
shows Q«say 1;constant z = 4 and die "x"»,
    "1\nERR x";
shows Q«use experimental :rakuast; 'say 1; constant z = 4 and say "x"; BEGIN say z'.AST.EVAL»,
    "4\n1\nx\n";
shows Q«loop (my $i = 0 or 5, my $j = 3; ;) { say $i, $j; last }»,
    "03\n";
shows Q«loop (my $i = 0 ==> print(); ;) { say $i; last }»,
    "00\n";
shows Q«my $s := (1,2).map({ .say; $_ }); ?$s; $s; say "k"»,
    "1\nk\n";
shows Q«my $s := (1,2).map({ .say; $_ }); my $b = ?$s; $s; say $s»,
    "1\n2\n(1 2)\n";
shows Q«my $s := (1,2).map({ .say; $_ }); my $b = ?$s; $s.sink; say $s»,
    "1\n2\n(1 2)\n";
shows Q«my $s := (1,2).map({ .say; $_ }); my $b = ?$s; for $s { }; say $s»,
    "1\n2\n(1 2)\n";
shows Q«my $s := (1,2).map({ .say; $_ }); my $b = ?$s; my @a = $s; say $s»,
    "1\n2\n(1 2)\n";
shows Q«sub f { (1,2).map({ .say; $_ }) }; f() || 5; say "k"»,
    "1\nk\n";
shows Q«(1,2).map({ .say; $_ }) || 5; say "k"»,
    "1\nk\n";
shows Q«(1,2).map({ .say; $_ }) or 5; say "k"»,
    "1\nk\n";
