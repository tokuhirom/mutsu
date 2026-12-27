//! The supported entry points (ADR-21905 Amendment 1), as a tool that links
//! only this crate uses them: no interpreter is installed in this process.

use mutsu_syntax::{ParseOptions, RakuAstNode, parse, walk};

const STACK: usize = 64 * 1024 * 1024;

/// Run `f` the way the crate documentation asks a caller to: on a thread
/// with a large stack and its guard armed.
fn on_parser_thread<R: Send + 'static>(f: impl FnOnce() -> R + Send + 'static) -> R {
    std::thread::Builder::new()
        .stack_size(STACK)
        .spawn(move || {
            mutsu_syntax::arm_stack_guard(STACK);
            f()
        })
        .and_then(|t| {
            t.join()
                .map_err(|_| std::io::Error::other("parser thread panicked"))
        })
        .expect("the parser thread finishes")
}

fn classes(node: &RakuAstNode) -> Vec<(String, usize)> {
    let mut out = Vec::new();
    walk(node, &mut |n, depth| {
        out.push((n.class.printed_name().to_string(), depth))
    });
    out
}

#[test]
fn parse_returns_the_rakuast_statement_list() {
    let found = on_parser_thread(|| {
        let parsed = parse("if 1 { say 2 }", &ParseOptions::default());
        assert!(parsed.diagnostics.is_empty(), "{:?}", parsed.diagnostics);
        classes(parsed.tree().expect("a tree"))
    });
    assert_eq!(found[0], ("RakuAST::StatementList".to_string(), 0));
    assert!(
        found.contains(&("RakuAST::Statement::If".to_string(), 1)),
        "{found:?}"
    );
    assert!(
        found
            .iter()
            .any(|(c, _)| c.starts_with("RakuAST::Call::Name")),
        "{found:?}"
    );
}

#[test]
fn nothing_runs_while_parsing() {
    let parsed = on_parser_thread(|| {
        let parsed = parse("BEGIN { die 'ran' }; say 1;", &ParseOptions::default());
        (parsed.diagnostics.is_empty(), parsed.tree().is_some())
    });
    assert_eq!(parsed, (true, true));
}

#[test]
fn json_carries_constructor_form_and_positions() {
    let json =
        on_parser_thread(|| parse("my $x = 1;\nsay $x;", &ParseOptions::default()).to_json());
    assert_eq!(json["errors"], serde_json::json!([]));
    let tree = &json["tree"];
    assert_eq!(tree["class"], "RakuAST::StatementList");
    assert_eq!(tree["ctor"], "new");
    let second = &tree["fields"][1]["value"];
    assert_eq!(second["class"], "RakuAST::Statement::Expression");
    assert_eq!(second["line"], 2);
    assert_eq!(second["from"], 11);
}

#[test]
fn a_parse_error_keeps_the_rest_of_the_tree() {
    let (diagnostics, statements) = on_parser_thread(|| {
        let parsed = parse("say 1;\nsay 2 3;\nsay 4;\n", &ParseOptions::default());
        let statements = parsed.tree().map_or(0, |t| t.fields.len());
        (parsed.diagnostics, statements)
    });
    assert!(!diagnostics.is_empty());
    assert_eq!(diagnostics[0].line, Some(2), "{diagnostics:?}");
    assert!(
        statements >= 2,
        "the readable statements stay: {statements}"
    );
}

/// `sub f($a) { my $x = $a + $a + ... }` with `terms` operands.
fn infix_chain(terms: usize) -> String {
    format!("sub f($a) {{ my $x = {}; }}", vec!["$a"; terms].join(" + "))
}

#[test]
fn a_long_infix_chain_parses_to_a_tree() {
    // Past the old fixed nesting limit of 1,024 (#22627).
    let (diagnostics, applies, json) = on_parser_thread(|| {
        let parsed = parse(&infix_chain(1500), &ParseOptions::default());
        let mut applies = 0;
        if let Some(tree) = parsed.tree() {
            walk(tree, &mut |n, _| {
                if n.class.printed_name() == "RakuAST::ApplyInfix" {
                    applies += 1;
                }
            });
        }
        let json = parsed.to_json().to_string().len();
        (parsed.diagnostics.len(), applies, json)
    });
    assert_eq!((diagnostics, applies), (0, 1499));
    assert!(json > 0);
}

#[test]
fn an_infix_chain_too_long_for_the_stack_is_a_diagnostic() {
    // It used to abort the process with a stack overflow (#22627).
    let messages = on_parser_thread(|| {
        let parsed = parse(&infix_chain(30_000), &ParseOptions::default());
        parsed
            .diagnostics
            .iter()
            .map(|d| d.message.clone())
            .collect::<Vec<_>>()
    });
    assert!(
        messages.iter().any(|m| m.contains("Too deep recursion")),
        "{messages:?}"
    );
}

/// The constructs of #22772, one per line, as kfly8 reported them: rakudo
/// 2026.11 parses each, so `parse` reports no diagnostics.
#[test]
fn rakudo_parse_parity_22772() {
    const ROWS: &[&str] = &[
        "given gather take 1 for 1 -> @c { say @c }",
        "use Encode:from<Perl5> <encode decode>; say \"ok\"",
        "use lib:from<Perl5>; say \"ok\"",
        "given do 1 for 1 { .say }",
        "while 1 -> $a, $b? { say $a; last }",
        "my $n = 0; until $n -> $a, $b? { say $a; $n = 1 }",
        "say 1 S&& 2",
        "say 1 S... 2",
        "say (* S&& 2)(1)",
        "say (* S... 2)(1)",
        "say (1 !or 0)",
        "say (1 !xor 0)",
        "say 1 X!and 2",
        "say 1 X!&& 2",
        "say 1 X!or 0",
        "my $a = 4; $a %%= 2; say $a",
        "my $a = 4; $a [%%]= 2; say $a",
        "use v6.e.PREVIEW; say (for ^1 { last [9] })",
        "use v6.e.PREVIEW; say (for ^1 { next [9] })",
        "say keys -> { }",
        "say values -> { }",
        "say pairs -> { }",
        "for ([[2],],) -> [[$b]] { say $b }",
        "for 1 -> |c { say c[0] }",
        "say (react { })",
        "given 1 -> $x, $y? { say $x }",
        // Rows 27-32 (#22807).
        "with 1 -> |c { say c[0] }",
        "with Nil { } orwith 1 -> $v, $w? { say $v }",
        "with Nil { } orwith 1 -> |c { say c[0] }",
        "$_ = 1; .=succ && 1; say $_",
        "$_ = 1; .=succ || 1; say $_",
        "$_ = 1; .=succ // 1; say $_",
    ];
    let failures = on_parser_thread(|| {
        ROWS.iter()
            .filter_map(|row| {
                let parsed = parse(row, &ParseOptions::default());
                (!parsed.diagnostics.is_empty()).then(|| format!("{row}: {:?}", parsed.diagnostics))
            })
            .collect::<Vec<_>>()
    });
    assert!(failures.is_empty(), "{failures:#?}");
}

/// The constructs of #22962 (the hang of section 1, then rows 1-37), as kfly8
/// reported them: rakudo 2026.11 parses each, so `parse` reports no
/// diagnostics, and none of them hangs.
#[test]
fn rakudo_parse_parity_22962() {
    const ROWS: &[&str] = &[
        "say (react for 1 { })",
        "(FIRST for 1 { })",
        "[react for 1 { }]",
        "my $a = (react for 1 { })",
        "my class C { } for 1;",
        "my class C { } while 0;",
        "my enum E <a b> if 1;",
        "my subset S of Int if 1;",
        "my $x = do { 1 } for 1;",
        "(L: do for ^3 { $_ }).List;",
        "use v6.e.PREVIEW; say (L: hyper for ^5 { $_ }).List;",
        "repeat -> $x { } until 1;",
        "repeat -> { } while 0;",
        "given 1 -> { }",
        "grammar G { token tok:sym(\"a\" ~ \"b\") { <sym> } }",
        "grammar G { token tok:sym[\"ab\"] { <sym> } }",
        "grammar G { proto token tok:sym(\"ab\") { <sym> } }",
        "my @a = 1..3; @a .= [1];",
        "my %h = a => 1; %h .= {1};",
        "my %h = a => 1; %h .= <a>;",
        "my $s = 1; $s .= (1);",
        "my @a; @a[] = 1;",
        "my %h; %h{} = 1;",
        "my &f = *.pred; say (&f o= &f);",
        "my &f = *.pred; &f ∘= &f;",
        "my $b = 3 %% 1 :flag;",
        "my $b = 3 cmp 1 :flag;",
        "say (3 max 1 :flag);",
        "my $b = 2 R+ 3 :flag;",
        "sub infix:<pw>($a, $b, :$mod = 0) { $a ** $b + $mod }; my class A { has $.x is default(2 Rpw 3 :mod(1)) }",
        "sub infix:<same-as>($a, $b) is equiv(&infix:<==>) { $a == $b }; say 1 !same-as 2;",
        "say (FIRST my $x = 5);",
        "for 1 { say (FIRST { 1 }) }",
        "for 1 { say (NEXT { 1 }) }",
        "for 1 { say (LAST { 1 }) }",
        "sub s { say (PRE { 1 }) }",
        "sub s { say (POST { 1 }) }",
        "sub s { say (KEEP { 1 }) }",
        "sub s { say (UNDO { 1 }) }",
        "react { say (CLOSE { 1 }) }",
        "supply { say (QUIT { 1 }) }",
    ];
    let failures = on_parser_thread(|| {
        ROWS.iter()
            .filter_map(|row| {
                let parsed = parse(row, &ParseOptions::default());
                (!parsed.diagnostics.is_empty()).then(|| format!("{row}: {:?}", parsed.diagnostics))
            })
            .collect::<Vec<_>>()
    });
    assert!(failures.is_empty(), "{failures:#?}");
}

/// The generated-search rows of #22962 fixed in part 2: meta operators over
/// any core infix, bracketed infixes, reductions, pointy signatures the
/// general signature parser reads, an infix after an uninitialized
/// declaration, `handles` terms, curly-quote operands and more.
#[test]
fn rakudo_parse_parity_22962_part2() {
    const ROWS: &[&str] = &[
        "use experimental :will-complain; my $x will complain { \"x\" } = 1;",
        "my role R[::T] { has T:D $!x }",
        "my role R[::T] { has T:D $!x is built }",
        "my role R { my class C does Positional[::?CLASS] { } }",
        "class O { my class C does Positional[::?CLASS] { } }",
        "role R { my class C does Positional[::?ROLE] { } }",
        "say 1 R<=> 2",
        "my @a; my @b; say @a R»+« @b",
        "my ($a, $b); ($a, $b) X= 1",
        "my @a; my @b; say @a Z& @b",
        "my @a; my @b; say @a Z(<) @b",
        "my @a; my @b; say @a Z<=> @b",
        "my @a; my @b; say @a Z=~= @b",
        "my @a; my @b; say @a Z?| @b",
        "my @a; my @b; say @a Z^... @b",
        "my @a; my @b; say @a Z»+« @b",
        "my @a; my @b; say @a Z≡ @b",
        "my @a; my @b; say @a Z⊂ @b",
        "say 1 Z⩵ 2",
        "my ($a, $b); ($a, $b) Z= 1, 2",
        "my $a; $a [%]= 2",
        "my $a; $a [&]= 2",
        "sub g($a, $b) { }; my $x = 1; $x [&g]= 2",
        "say 1 [&] 2",
        "say 1 [&&] 2",
        "say 1 [(-)] 2",
        "say 1 [..] 2",
        "say 1 [=>] 2",
        "say 1 [»+«] 2",
        "say 1 [|] 2",
        "say 1 [×] 2",
        "say 1 [≤] 2",
        "say 1 ... 5 ... 1",
        "my $c.()",
        "my $c .. 2",
        "my $c R+= 2",
        "my @c Z+= 1, 2",
        "my @c »+=» 1",
        "my $c».say",
        "my $c ∪= 2",
        "my $c eq 2",
        "for 1 -> +a { }",
        "for 1 -> 1 { }",
        "for 1 -> :$a { }",
        "for 1 -> --> Int { }",
        "for 1 -> \\a = 1 { }",
        "for 1 -> Int { }",
        "class C { has $.a handles %(:b<c>) }",
        "class C { has $.a handles ['b', 'c'] }",
        "class C { has $.a handles { b => 'c' } }",
        "class C { has $.a handles ‘b’ }",
        "class C { has $.a handles rx/a/ }",
        "class C { has $.a handles Any }",
        "class C { has $.a handles «b c» }",
        "if 1 -> $a, { }",
        "sub infix:<foo>($a, $b) { }; say 1 Sfoo 2",
        "sub infix:<♥>($a, $b) is equiv(&infix:<==>) { }; say 1 !♥ 2",
        "INIT { 1 } andthen 2",
        "my $c = -> $a;; $b { }",
        "my $c = -> Int $? { }",
        "my $c = -> &c:(Int) { }",
        "my $c = -> |c is raw { }",
        "my $c = -> Int ::T $a { }",
        "my $c = -> Int :a($b) { }",
        "my $c = -> \\a where * > 1 { }",
        "my $c = -> Int $a where * > 1 = 2 { }",
        "say +“42”",
        "say +｢42｣",
        "react { 1 } for 1",
        "my $a = react 1",
        "my @a; say [=~=] @a",
        "my @a; say [^...] @a",
        "say [⩵] 1, 2",
        "say \"a\" ~< 1",
        "my $a; $a −= 2",
    ];
    let failures = on_parser_thread(|| {
        ROWS.iter()
            .filter_map(|row| {
                let parsed = parse(row, &ParseOptions::default());
                (!parsed.diagnostics.is_empty()).then(|| format!("{row}: {:?}", parsed.diagnostics))
            })
            .collect::<Vec<_>>()
    });
    assert!(failures.is_empty(), "{failures:#?}");
}

/// More rows of #22962 that rakudo 2026.11 parses (part 3): name adverbs on
/// `subset`/`enum`/`anon class`, `module ::N`, trait arguments, a block as an
/// infix operand, `$::x`/`&::f`, user infixes under `=`/`R`/`Z`, `eager { }`
/// and `whenever` over a list.
#[test]
fn rakudo_parse_parity_22962_part3() {
    const ROWS: &[&str] = &[
        "subset S:ver<1> of Int",
        "anon class N:ver<1> { }",
        "enum E:ver<1> <a b>",
        "{ $_ } == 1",
        "{ $_ } => 1",
        "{ $_ } ~~ Int",
        "module ::N { }",
        "eager { 1 }",
        "sub f($a) is export(#`( c ) :a) { }",
        "use NativeCall; sub f() is native('c' #`( c )) { * }",
        "class K { has $.v is rw() }",
        "sub f() is rw() { }",
        "sub f($a) is DEPRECATED(\"g\", \"1\", \"2\") { }",
        "class C { has $.a is required(‘because’) }",
        "class C { has $.a is required(q{because}) }",
        "class C { has $.a is required(\"a\" ~ \"b\") }",
        "sub f($a) is DEPRECATED( \"x\" ) { }",
        "sub infix:<♥>($a, $b) { }; my $x; say $x ♥= 2",
        "sub infix:<♥>($a, $b) { }; my $x; $x R♥= 2",
        "sub infix:<♥>($a, $b) { }; my $x; $x Z♥= 2",
        "our $x; my $c = $::x",
        "sub f { }; my $c = &::f",
        "react { whenever 1, 2 { } }",
    ];
    let failures = on_parser_thread(|| {
        ROWS.iter()
            .filter_map(|row| {
                let parsed = parse(row, &ParseOptions::default());
                (!parsed.diagnostics.is_empty()).then(|| format!("{row}: {:?}", parsed.diagnostics))
            })
            .collect::<Vec<_>>()
    });
    assert!(failures.is_empty(), "{failures:#?}");
}

/// Regex rows of #22962 that rakudo 2026.11 parses (part 4): aliases over
/// any assertion, curly-quoted atoms, `:!i`, `m:x(2)(...)`, and an embedded
/// comment in a code block.
#[test]
fn rakudo_parse_parity_22962_part4() {
    const ROWS: &[&str] = &[
        "say \"ab\" ~~ m:x(2)(a)",
        "say \"ab\" ~~ / <x'y=alpha> /",
        "say \"ab\" ~~ / <x=?{ 1 }> /",
        "say \"ab\" ~~ / <x=?before a> /",
        "my regex r($x) { a }; say \"ab\" ~~ / <x=r a> /",
        "say \"ab\" ~~ / <.x=alpha> /",
        "say \"ab\" ~~ / <x=y=alpha> /",
        "say \"ab\" ~~ / a { #`( c ) say 1 } b /",
        "my regex r:!i { a }",
        "say \"ab\" ~~ m:!i/a/",
        "my regex r($x) { a }; say \"ab\" ~~ / <.r a> /",
        "say \"ab\" ~~ / ’a’ /",
        "say \"ab\" ~~ / ”a” /",
        "say \"ab\" ~~ / „a“ /",
        "grammar G { token a { a { self.panic(„x“) } } }",
    ];
    let failures = on_parser_thread(|| {
        ROWS.iter()
            .filter_map(|row| {
                let parsed = parse(row, &ParseOptions::default());
                (!parsed.diagnostics.is_empty()).then(|| format!("{row}: {:?}", parsed.diagnostics))
            })
            .collect::<Vec<_>>()
    });
    assert!(failures.is_empty(), "{failures:#?}");
}

/// Declarator-list rows of #22962 that rakudo 2026.11 parses (part 5): a
/// `my (...)` group written as a full signature, and `of`/`does`/`will`
/// after the group.
#[test]
fn rakudo_parse_parity_22962_part5() {
    const ROWS: &[&str] = &[
        "my ($v, $w) does Positional",
        "my ($v, $w) of Int",
        "my ($v, $w) will begin { 1 }",
        "my (**@a) = 1",
        "my (+@a) = 1",
        "my (@a [$b, $c]) = 1",
        "my ([$a, $b]) = 1",
        "my (|c) = 1",
        "my (1) = 1",
        "my (:a($b)) = 1",
        "my (:$a!) = 1",
        "my ($a!) = 1",
        "my ($a --> Int) = 1",
        "my (\\a is raw) = 1",
        "my ((:$b, :$c)) = 1",
        "my (Pair $p (:$key, :$value)) = 1",
    ];
    let failures = on_parser_thread(|| {
        ROWS.iter()
            .filter_map(|row| {
                let parsed = parse(row, &ParseOptions::default());
                (!parsed.diagnostics.is_empty()).then(|| format!("{row}: {:?}", parsed.diagnostics))
            })
            .collect::<Vec<_>>()
    });
    assert!(failures.is_empty(), "{failures:#?}");
}

/// More rows of #22962 that rakudo 2026.11 parses (part 6): postfixes after
/// an unspace, a class-qualified topic method, named anonymous regexes, and
/// `:&infix:<+>`.
#[test]
fn rakudo_parse_parity_22962_part6() {
    const ROWS: &[&str] = &[
        "say (:&infix:<+>)",
        "my $r = anon token a { a }",
        "my $r = token :: { a }",
        "say .Int::abs",
        "sub postcircumfix:<⟨ ⟩>($a, $b) { }; my $x; say $x\\ ⟨1⟩",
        "sub postfix:<ms>($a) { }; my $x; say $x\\ms",
        "my $x; say $x\\ ²",
        "my $x; say $x\\ i",
    ];
    let failures = on_parser_thread(|| {
        ROWS.iter()
            .filter_map(|row| {
                let parsed = parse(row, &ParseOptions::default());
                (!parsed.diagnostics.is_empty()).then(|| format!("{row}: {:?}", parsed.diagnostics))
            })
            .collect::<Vec<_>>()
    });
    assert!(failures.is_empty(), "{failures:#?}");
}

/// More rows of #22962 that rakudo 2026.11 parses (part 7): symbol prefixes
/// and terms, declarations as values, hyper `.=`, feeds after `say`, literal
/// parameters, and regex assertions.
#[test]
fn rakudo_parse_parity_22962_part7() {
    const ROWS: &[&str] = &[
        "say 1 ==> say()",
        "my @a; say @a».=abs",
        "my (Int $?) = 1",
        "sub term:<♥> { 1 }; say -♥",
        "my $r = my token a { a }",
        "my token enum { a }",
        "say \"ab\" ~~ / <?~~> /",
        "say \"ab\" ~~ /:i(True) a/",
        "say \"ab\" ~~ / <::alpha> /",
        "sub f(--> “a”) { }",
        "sub f(q{a}) { }",
        "sub infix:<is>($a, $b) { }; say 1 is 2",
        "sub prefix:<√>($a) is looser(&infix:<+>) { }; say √4",
        "sub prefix:<√>($a) { }; my @a; say √«@a",
        "my $v but True",
        "my $x; $x .= Int::abs",
        "say \"{ ‘a}’ }\"",
        "sub postcircumfix:<⟦ ⟧>($a, $b) { }; my $x; say $x.⟦ 1 ⟧",
        "qx-l: for 1 { next qx-l }",
        "say «a „b c“»",
        "say qqx:!c/echo/",
        "say qx:s/echo/",
        "my $a; say \"$::('a')\"",
        "unit sub MAIN() is export;",
    ];
    let failures = on_parser_thread(|| {
        ROWS.iter()
            .filter_map(|row| {
                let parsed = parse(row, &ParseOptions::default());
                (!parsed.diagnostics.is_empty()).then(|| format!("{row}: {:?}", parsed.diagnostics))
            })
            .collect::<Vec<_>>()
    });
    assert!(failures.is_empty(), "{failures:#?}");
}

/// More rows of #22962 that rakudo 2026.11 parses (part 8): a hyper over
/// `+<`, a DOC phaser as a value, apostrophes in attribute names, operator
/// constants and `require … :from<…>`.
#[test]
fn rakudo_parse_parity_22962_part8() {
    const ROWS: &[&str] = &[
        "my @a; my @b; @a >>+<<< @b",
        "my $a = DOC BEGIN { 1 }",
        "class C { has $.a'b }",
        "constant infix:<plus> = &infix:<+>",
        "require Foo:from<Perl5>;",
    ];
    let failures = on_parser_thread(|| {
        ROWS.iter()
            .filter_map(|row| {
                let parsed = parse(row, &ParseOptions::default());
                (!parsed.diagnostics.is_empty()).then(|| format!("{row}: {:?}", parsed.diagnostics))
            })
            .collect::<Vec<_>>()
    });
    assert!(failures.is_empty(), "{failures:#?}");
}

/// #22962 part 11: `will` on a routine, bare `&`, `has` and `whenever` as
/// terms, `S,`, type captures with traits, and `infix:<{>`.
#[test]
fn rakudo_parse_parity_22962_part11() {
    const ROWS: &[&str] = &[
        "multi trait_mod:<will>(Routine:D $r, $block, :$prefix!) { }; sub s will prefix { \"p-\" } { \"m\" }",
        "multi trait_mod:<will>(Routine:D $r, $block, :$prefix!) { }; class K { method m will prefix { \"p-\" } { \"m\" } }",
        "class C { method m { C.WHO::<a> } }",
        "{ say & }",
        "class K { has $.v but True }",
        "say 1 S, 2",
        "class A { method a:x() { } }",
        "role R[::T (Int)] { }",
        "role R[::T is copy] { }",
        "sub infix:<{>($a, $b) { }; say 1 { 2",
        "react { (whenever 1 { }).close }",
    ];
    let failures = on_parser_thread(|| {
        ROWS.iter()
            .filter_map(|row| {
                let parsed = parse(row, &ParseOptions::default());
                (!parsed.diagnostics.is_empty()).then(|| format!("{row}: {:?}", parsed.diagnostics))
            })
            .collect::<Vec<_>>()
    });
    assert!(failures.is_empty(), "{failures:#?}");
}

/// #22962 part 10: the rows first taken for non-bugs.
#[test]
fn rakudo_parse_parity_22962_part10() {
    const ROWS: &[&str] = &[
        "say \"ab\" ~~ / :dba('x') a /",
        "class N:: { }",
        "my ($a is default(1)) = 1",
        "my ($a, $b) .= new",
        "say 1 \u{2047} 2 \u{203c} 3",
        "say 1\u{bd}",
        "say 1 . abs",
        "say [+]<1 2>",
        "sub qx { }; qx()",
        "sub require($a) { }; require(1)",
        "sub f { } + 1",
        "=begin pod\n=begin code\n=end pod\n=end code\n=end pod\nsay 1",
    ];
    let failures = on_parser_thread(|| {
        ROWS.iter()
            .filter_map(|row| {
                let parsed = parse(row, &ParseOptions::default());
                (!parsed.diagnostics.is_empty()).then(|| format!("{row}: {:?}", parsed.diagnostics))
            })
            .collect::<Vec<_>>()
    });
    assert!(failures.is_empty(), "{failures:#?}");
}

/// #22962 part 9: empty statements in a semilist, apostrophe identifiers that
/// start with a term or prefix word, `do if` followed by an infix, and
/// variable traits beside `is dynamic` / `will`.
#[test]
fn rakudo_parse_parity_22962_part9() {
    const ROWS: &[&str] = &[
        "my @a is default(1) will enter { .push(42) };",
        "my @a is dynamic is default(1);",
        "my @a is dynamic will enter { 1 };",
        "do if 1 { } <=> 1",
        "do if 0 { } elsif 1 { } <=> 1",
        "my $a = (;)",
        "my @a; say @a[1;;2]",
        "my $a = (1;;2)",
        "my $a = (;1;;)",
        "sub True'x { }; True'x()",
        "sub lazy'x { }; lazy'x()",
        "sub now'x { }; now'x()",
    ];
    let failures = on_parser_thread(|| {
        ROWS.iter()
            .filter_map(|row| {
                let parsed = parse(row, &ParseOptions::default());
                (!parsed.diagnostics.is_empty()).then(|| format!("{row}: {:?}", parsed.diagnostics))
            })
            .collect::<Vec<_>>()
    });
    assert!(failures.is_empty(), "{failures:#?}");
}

/// #23068: pragma statements in a semilist, and calls of extended names.
#[test]
fn rakudo_parity_23068() {
    const ROWS: &[&str] = &[
        "(use Test; 3)",
        "[use Test; 3]",
        "(3; use Test)",
        "(use Test)",
        "(no strict; 3)",
        "(need Test; 3)",
        "sub a:x() { 5 }; a:x()",
        "sub a:x(3) { 5 }; a:x(3)",
        "sub a:x[\"b\"]() { }",
        "my $x = 3; $x½",
    ];
    let failures = on_parser_thread(|| {
        ROWS.iter()
            .filter_map(|row| {
                let parsed = parse(row, &ParseOptions::default());
                (!parsed.diagnostics.is_empty()).then(|| format!("{row}: {:?}", parsed.diagnostics))
            })
            .collect::<Vec<_>>()
    });
    assert!(failures.is_empty(), "{failures:#?}");
}

/// #23182: an `also is` trait with an argument, `will complain` on a type,
/// and a reduction with a flip-flop.
#[test]
fn rakudo_parity_23182() {
    const ROWS: &[&str] = &[
        "multi trait_mod:<is>(Mu:U $c, :$rec!) { }; class C { also is rec(1); }",
        "multi trait_mod:<is>(Mu:U $c, :$rec!) { }; class C { also is rec<a>; }",
        "multi trait_mod:<is>(Mu:U $c, :$rec!) { }; role C { also is rec(1); }",
        "multi trait_mod:<is>(Mu:U $c, :$rec!) { }; grammar C { also is rec(1); }",
        "multi trait_mod:<is>(Mu:U $c, :$rec!) { }; module C { also is rec(1); }",
        "multi trait_mod:<is>(Mu:U $c, :$rec!) { }; package C { also is rec; }",
        "multi trait_mod:<is>(Mu:U $c, :$rec!) { }; unit class C; also is rec(1);",
        "class C { also is hidden; }",
        "grammar C { also is rw; }",
        "use experimental :will-complain; class C will complain { 1 } { }",
        "use experimental :will-complain; grammar C will complain { 1 } { }",
        "[ff] 1, 2;",
        "[\\fff] 1, 2;",
        "[Rff^] 1, 2;",
    ];
    let failures = on_parser_thread(|| {
        ROWS.iter()
            .filter_map(|row| {
                let parsed = parse(row, &ParseOptions::default());
                (!parsed.diagnostics.is_empty()).then(|| format!("{row}: {:?}", parsed.diagnostics))
            })
            .collect::<Vec<_>>()
    });
    assert!(failures.is_empty(), "{failures:#?}");
}

/// #23912: forms that stopped parsing, all accepted by `raku -c`.
#[test]
fn rakudo_parity_23912() {
    const ROWS: &[&str] = &[
        "my ($a, $b); :($a, $b) := (1, 2);",
        "my $a; :(:$a is raw) := \\(:a(1));",
        "my $f; :($, $f, *@) := (1, 2, 3);",
        "my $f; :(:foo($f)) := \\(:foo(1));",
        ":(Int $) := (1,);",
        "sub infix:<::>($a, $b) is assoc<list> { }",
        "proto infix:<::>(|) is assoc<list> {*}",
        "sub postfix:<:x>($a) is looser(&infix:<+>) { }",
        "sub circumfix:<:a b:>($a) is looser(&infix:<+>) { }",
        "my ($x is rw = 1) = 1;",
        "my ($x? is rw) = 1;",
        "q:v//;",
        "q:v/12/;",
        "Q:v{};",
        "{ 1 }\\.b",
        "{ 1 }\\\n.b",
        "{ 1 }\\ + 1",
        "class Z { has $.x is default(constant X = 1) }",
    ];
    let failures = on_parser_thread(|| {
        ROWS.iter()
            .filter_map(|row| {
                let parsed = parse(row, &ParseOptions::default());
                (!parsed.diagnostics.is_empty()).then(|| format!("{row}: {:?}", parsed.diagnostics))
            })
            .collect::<Vec<_>>()
    });
    assert!(failures.is_empty(), "{failures:#?}");
}

/// #23912: text after a heredoc's marker that starts no statement is reported,
/// where it used to split a character.
#[test]
fn a_stray_character_after_a_heredoc_marker_is_reported() {
    let reported = on_parser_thread(|| {
        let parsed = parse("q:to[E];｣\nE\n", &ParseOptions::default());
        !parsed.diagnostics.is_empty()
    });
    assert!(reported);
}

/// #24891: rows of a module corpus that rakudo reads. `Foo` is not found, so
/// a name nothing declares may be one of its exports.
#[test]
fn rakudo_parse_parity_24891() {
    const ROWS: &[&str] = &[
        "use Foo; my T ($a, $b);",
        "use Foo; class C { has T ($.x, $.y); }",
        "use Foo; my $x = POST;",
        "use Foo; my %h; %h{POST};",
        "use Foo; say (1 == QUIT);",
        "use Foo; my $x = default;",
        "default: say 1;",
        "CATCH { default: say 1 }",
        "if: say 1;",
        "(repeat -> $x { $x } while 0);",
        "sub f { take-rw if 1 }",
        "grammar G is repr('P6opaque') { }",
        "use v6.e.*;\nsay 1;",
        "use v6.d.2+;\nsay 1;",
        "use Foo; my $x = color .5, .01;",
        "class A { has $.θ = 1; method s { \"$.θ\" } }",
        "class A { method é { 1 }; method s { qq|$.é()| } }",
        "$_ = \"a5b\"; my $r = S[\\d] += 3;",
        "$_ = \"a5b\"; my $r = S{\\d} ~= \"x\";",
        "sub f(Int ($y, $z) = 1) { }",
        "my $s = :(Int ($y, $z) = 1);",
        "\"{ 1 \\ }\"",
        "$_ = \"a\"; s/a/{q:to/E/}/\n x\n E",
        "my &infix:<> = { $_ };",
        "my &postfix:<> = { $_ };",
        "my &prefix:<> = { $_ };",
    ];
    let failures = on_parser_thread(|| {
        ROWS.iter()
            .filter_map(|row| {
                let parsed = parse(row, &ParseOptions::default());
                (!parsed.diagnostics.is_empty()).then(|| format!("{row}: {:?}", parsed.diagnostics))
            })
            .collect::<Vec<_>>()
    });
    assert!(failures.is_empty(), "{failures:#?}");
}

/// #24891: rows rakudo refuses, which used to panic.
#[test]
fn unreadable_rows_of_24891_are_reported() {
    const ROWS: &[(&str, &str)] = &[
        ("5 [[]] 3;", "Missing infix inside []"),
        ("sub f() is DEPRECATED(') { }", "single quotes"),
        ("my T ($a, $b);", "Type 'T' is not declared"),
        ("my $x = POST;", "Whitespace required after keyword 'POST'"),
    ];
    let failures = on_parser_thread(|| {
        ROWS.iter()
            .filter(|(row, message)| {
                let parsed = parse(row, &ParseOptions::default());
                !parsed
                    .diagnostics
                    .iter()
                    .any(|diagnostic| diagnostic.message.contains(message))
            })
            .collect::<Vec<_>>()
    });
    assert!(failures.is_empty(), "{failures:#?}");
}

/// #24919: without the module scan the result depends on the source alone.
#[test]
fn module_scan_can_be_switched_off() {
    let dir = std::env::temp_dir().join(format!("mutsu-syntax-no-scan-{}", std::process::id()));
    std::fs::create_dir_all(&dir).expect("a temporary directory");
    std::fs::write(
        dir.join("ScanFoo.rakumod"),
        "unit module ScanFoo;\nsub infix:<plus>($a, $b) is export { $a + $b }\n",
    )
    .expect("the module is written");
    let source = format!(
        "use lib '{}';\nuse ScanFoo;\nsub f($a) {{ $a plus 3 }}\n",
        dir.display()
    );
    let missing = "use NoSuchModuleAnywhere;\nsub f($a) { $a plus 3 }\n";
    let found = on_parser_thread(move || {
        let errors = |source: &str, options: &ParseOptions| parse(source, options).diagnostics;
        let scan = ParseOptions::default();
        let no_scan = ParseOptions::default().with_module_scan(false);
        let with_builtin = "use Test;\nplan 1;\nok 1, 'fine';\n";
        [
            errors(&source, &scan),
            errors(&source, &no_scan),
            // The option holds for its own parse only.
            errors(&source, &scan),
            errors(missing, &scan),
            errors(with_builtin, &no_scan),
        ]
    });
    std::fs::remove_dir_all(&dir).expect("the directory is removed");
    let [scanned, unscanned, again, missing, with_builtin] = found;
    assert!(scanned.is_empty(), "{scanned:?}");
    assert_eq!(unscanned.len(), 1, "{unscanned:?}");
    assert_eq!(unscanned[0].line, Some(3));
    assert!(again.is_empty(), "{again:?}");
    // The same report as for a module that is not found.
    assert_eq!(unscanned[0].message, missing[0].message);
    assert!(with_builtin.is_empty(), "{with_builtin:?}");
}
