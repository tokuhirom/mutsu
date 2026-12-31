use crate::parser::fat_arrow::FatArrow;
use crate::parser::helpers::consume_unspace;
use crate::parser::helpers::ws1;
use crate::parser::parse_result::PError;
use crate::parser::stmt::keyword;

/// Check if input looks like it contains a binding operator `:=` or `::=`
/// before a statement terminator. Used to decide whether `try STMT` should
/// attempt parsing as an assignment/binding statement.
pub fn looks_like_binding(input: &str) -> bool {
    // Scan for `:=` before `;`, `}`, or end of input. Snap the 200-byte window
    // down to the nearest char boundary so a multi-byte char (e.g. `⚛`) straddling
    // byte 200 doesn't panic the slice.
    let mut search_len = input.len().min(200);
    while search_len > 0 && !input.is_char_boundary(search_len) {
        search_len -= 1;
    }
    let search = &input[..search_len];
    for (i, c) in search.char_indices() {
        if c == ';' || c == '}' {
            return false;
        }
        if c == ':' && search[i + 1..].starts_with('=') {
            return true;
        }
    }
    false
}

/// Whether `input` begins with a quote-language construct used as a term
/// (`q/.../`, `qq/.../`, `Q/.../`, `qw<>`, `q:to/END/`, ...). An undeclared
/// identifier followed by such a term is a no-paren listop call
/// (`meh q:to/END/`), but the `next`-char term gate in the identifier-call
/// parser did not recognize a `q`/`Q` opener, so the argument (notably a
/// heredoc) was stranded and the call failed to parse. This is a *pure*
/// predicate: it must NOT invoke the real quote parser, because parsing a
/// `q:to/…/` heredoc registers a leaked source region as a side effect, which
/// would then be registered a second time when the argument is really parsed.
pub fn starts_with_quote_construct(input: &str) -> bool {
    let word_end = input
        .find(|c: char| !c.is_ascii_alphabetic())
        .unwrap_or(input.len());
    // Recognized quote openers, including the fused word-quote adverb spellings.
    if !matches!(
        &input[..word_end],
        "q" | "qq" | "Q" | "qw" | "qww" | "qqw" | "qqww" | "Qw" | "Qww"
    ) {
        return false;
    }
    let after = &input[word_end..];
    // A colon adverb (`q:to/…/`, `q:w/…/`) — but not a `q::Foo` package name.
    if after.starts_with(':') {
        return !after.starts_with("::");
    }
    // Otherwise a delimiter must follow (optionally after whitespace, as raku
    // allows `q /.../`). Exclude `=` so the pair key `q => …` (and `q = …`) is
    // not misread as a `q`-quote with `=` as its delimiter; a word/`_` cannot be
    // a delimiter and means a longer identifier already excluded above.
    match after.trim_start().chars().next() {
        Some(c) => {
            !c.is_alphanumeric()
                && c != '_'
                && c != '='
                && c != ':'
                && !crate::parser::primary::string::is_closing_bracket(c)
        }
        None => false,
    }
}

/// Whether `name`, a word that is also a statement prefix (`lazy`, `eager`,
/// `hyper`, `race`, `sink`, `quietly`, ...), names an in-scope sigilless term
/// (`my \lazy`, `constant quietly`) at this occurrence, so it is that term and
/// not the prefix. rakudo takes the term when no whitespace follows the word
/// (`lazy[1]`, `lazy.elems`, `race*2`, `quietly;`, end of input) and the
/// prefix otherwise (`lazy + 1` is `lazy(+1)` there too) (#19364).
// Cost: O(d), d = enclosing parse scopes (one term-table probe each).
pub fn declared_term_shadows_prefix(name: &str, rest: &str) -> bool {
    !rest.starts_with(char::is_whitespace)
        && (crate::parser::stmt::simple::is_user_declared_value_term(name)
            // A routine of that name (`sub eager { }`, a slang's generated
            // `&eager`) is called the same way: `say(eager)` (BDD::Behave's
            // `let(:eager, ...)` barewords).
            // `quietly()` is still the ordinary call with parens.
            || (!rest.starts_with('(')
                && crate::parser::stmt::simple::is_user_declared_sub(name)))
}

/// Is `word` a nullary term keyword — a word that is a complete term on its
/// own, so it can neither take listop arguments nor be called?
///
/// These are rakudo's `term:sym<...>` tokens (`self`, `now`, `time`, `pi`, ...).
/// Because they are terms, what follows them is an *operator* position: rakudo
/// parses `self (-) %allowed` as set-difference and rejects `now (1)` as "two
/// terms in a row" rather than reading the parentheses as an argument list.
pub fn is_term_keyword(word: &str) -> bool {
    matches!(
        word,
        "i" | "e"
            | "pi"
            | "tau"
            | "Inf"
            | "NaN"
            | "True"
            | "False"
            | "Nil"
            | "self"
            | "Any"
            | "Mu"
            | "now"
            | "time"
            | "rand"
    )
}

/// Check if input starts with a term keyword (like `i`, `e`, `pi`, etc.)
/// that can appear as a listop argument without parentheses.
pub fn starts_with_term_keyword(input: &str) -> bool {
    let first = input.chars().next().unwrap_or('\0');
    if first == '\u{03C0}' || first == '\u{03C4}' || first == '\u{1D452}' {
        return true;
    }
    let word_end = input
        .find(|c: char| !c.is_alphanumeric() && c != '_')
        .unwrap_or(input.len());
    is_term_keyword(&input[..word_end])
}

/// Check if a name is a Raku keyword (not a function call).
pub fn is_keyword(name: &str) -> bool {
    matches!(
        name,
        "if" | "unless"
            | "for"
            | "while"
            | "until"
            | "given"
            | "when"
            | "loop"
            | "repeat"
            | "try"
            | "do"
            | "gather"
            | "sub"
            | "my"
            | "our"
            | "has"
            | "class"
            | "role"
            | "module"
            | "use"
            | "need"
            | "require"
            | "return"
            | "last"
            | "next"
            | "redo"
            | "die"
            | "say"
            | "print"
            | "put"
            | "note"
            | "with"
            | "without"
            | "supply"
            | "react"
            | "whenever"
            | "start"
            | "quietly"
            | "sink"
            | "list"
            | "cache"
            | "let"
    )
}

/// Prefix pseudo-routines (`WHAT $x`, `HOW $x`, `VAR $x`, ...) that take a
/// single term argument without parens, including a bare `{...}` term. Unlike
/// the generic no-paren-listop fallback, these must accept a `{` argument even
/// though it is ambiguous with a following statement's block in the general
/// case — a bare `{...}` right after one of these names is unambiguously its
/// hash-literal/block argument, never an enclosing construct's body.
pub fn is_prefix_pseudo_op(name: &str) -> bool {
    matches!(
        name,
        "WHAT" | "HOW" | "WHO" | "WHICH" | "WHERE" | "DEFINITE" | "VAR"
    )
}

/// Core routines whose signature is *entirely optional parameters*, so a
/// paren-less, argument-less use (`sleep;`, `my $x = exit;`) is a real zero-arg
/// call rather than a bare word.
///
/// The identifier-call parser's final fallback turns an unrecognised word into
/// `Expr::BareWord(name)`, i.e. the *string* `"sleep"`. For a routine that
/// genuinely requires an argument that is the right shape (the caller then
/// raises `Unsupported use of bare "..."`), but for one whose parameters are
/// all optional it silently drops the call: `sleep;` returned instantly instead
/// of sleeping forever, and `my $x = exit;` left `$x` as `Str "exit"` while
/// execution carried on. This table is the general answer, replacing the
/// ad-hoc arms that were rescuing one name per bug report.
///
/// Membership is measured against Rakudo, not guessed: a name belongs here iff
/// `raku -e 'my $x = NAME;'` compiles. Rakudo rejects a bare argument-requiring
/// routine at compile time — either with `Unsupported use of bare "say"`
/// (the Perl 5 unary carve-out) or with `Calling elems() will never work with
/// signature of the proto ($, *%)` — so a name that compiles there is one whose
/// signature really does accept zero arguments. Names that fail that check
/// (`say`, `ord`, `elems`, `floor`, `map`, `set`, `bag`, `sleep-until`, ...)
/// are deliberately absent and keep falling through to the bareword path.
///
/// One name Rakudo accepts is still excluded because mutsu has no zero-arg
/// routine behind it — compiling it to a call would trade a wrong value for a
/// worse error: `parse-names` (implemented only as a method bypass, so a
/// zero-arg call is "Unknown function"). `take` and `take-rw` die at run time
/// as rakudo's do (#20279).
///
/// `callframe`/`caller`/`return`/`return-rw` also take no arguments but are
/// handled by their own *ungated* arm at the call site, because they must
/// compile to a call even when what follows is not a statement terminator.
pub fn is_zero_arg_callable_builtin(name: &str) -> bool {
    matches!(
        name,
        "await"
            | "chdir"
            | "cross"
            | "die"
            | "dir"
            | "exit"
            | "fail"
            | "flat"
            | "get"
            | "hash"
            | "item"
            | "join"
            | "lines"
            | "max"
            | "min"
            | "minmax"
            | "note"
            | "proceed"
            | "prompt"
            | "repeated"
            | "repl"
            | "roundrobin"
            | "run"
            | "sleep"
            | "sleep-timer"
            | "slip"
            | "slurp"
            | "sort"
            | "squish"
            | "succeed"
            | "sum"
            | "take"
            | "take-rw"
            | "undefine"
            | "unique"
            | "val"
            | "warn"
            | "words"
            | "zip"
    )
}

/// Check if a name is a listop (can take args without parens).
pub fn is_listop(name: &str) -> bool {
    matches!(
        name,
        "shift"
            | "unshift"
            | "push"
            | "pop"
            // `append`/`prepend` take a comma list like `push`/`unshift`:
            // `$x ?? append @a, $y !! ...` (MinG) appends `$y`.
            | "append"
            | "prepend"
            | "grep"
            | "map"
            | "sort"
            | "classify"
            | "categorize"
            | "any"
            | "all"
            | "none"
            | "one"
            | "print"
            | "say"
            | "put"
            | "note"
            // `dd` is a list operator like `note` (#19082).
            | "dd"
            | "return"
            | "die"
            | "fail"
            | "warn"
            | "make"
            | "take"
            | "take-rw"
            | "emit"
            // Multi-dispatch redispatch primitives accept listop arguments,
            // including topic method calls such as `samewith .contents`.
            | "samewith"
            | "callwith"
            | "callsame"
            | "nextwith"
            | "nextsame"
            | "split"
            | "index"
            | "indices"
            | "join"
            | "abs"
            | "exp"
            | "log"
            | "log2"
            | "log10"
            | "sqrt"
            | "sin"
            | "cos"
            | "tan"
            | "asin"
            | "acos"
            | "atan"
            | "sec"
            | "cosec"
            | "cotan"
            | "asec"
            | "acosec"
            | "acotan"
            | "sign"
            | "ceiling"
            | "floor"
            | "round"
            | "truncate"
            | "conj"
            | "reverse"
            | "unique"
            | "squish"
            | "repeated"
            | "min"
            | "max"
            | "sum"
            | "pick"
            | "roll"
            | "sleep"
            | "sleep-timer"
            | "sleep-until"
            | "dir"
            | "open"
            | "elems"
            | "end"
            | "uniprop"
            | "uniprops"
            | "unimatch"
            | "uniname"
            | "uninames"
            | "unival"
            | "univals"
            | "lines"
            // `get -> 'x' { ... }` (Cro's router `get`, before its `use`
            // resolves) passes the block, as for any listop.
            | "get"
            | "words"
            | "val"
            | "prompt"
            // `keys -> { }`: a pointy block argument (rakudo: `(0)`).
            | "keys"
            | "values"
            | "pairs"
            | "repl"
            | "slurp"
            | "spurt"
            | "undefine"
            | "unlink"
            // `item $x` / `item [1,2,3]` — the item-context coercion. Without
            // it, `@vars.push: item [...]` (rakudo's own Test.rakumod saves its
            // state that way) parsed `item` as a bare word and dropped the
            // array literal entirely.
            | "item"
    ) || is_expr_listop(name)
}

/// Functions that take multiple comma-separated expression arguments in listop style.
/// These are parsed with full expression arguments (not just primaries).
/// Test/Test::Util functions are NOT listed here — they are registered dynamically
/// via `register_module_exports()` when `use Test` / `use Test::Util` is parsed.
pub fn is_expr_listop(name: &str) -> bool {
    matches!(
        name,
        "EVAL"
            | "flat"
            | "is_run"
            | "slip"
            | "produce"
            | "reduce"
            | "run"
            | "shell"
            | "indir"
            | "cross"
            | "zip"
            | "roundrobin"
            | "rotor"
            | "await"
            | "sleep"
            | "sleep-timer"
            | "sleep-until"
            | "dir"
            | "first"
            | "deepmap"
            | "nodemap"
            | "duckmap"
            | "make"
            | "take"
            | "take-rw"
            | "snip"
            | "snitch"
            | "set"
            | "bag"
            | "mix"
            | "hash"
    ) || crate::parser::stmt::simple::is_imported_function(name)
}

/// True when `input` begins with a builtin function word that produces a value
/// usable as a term argument — a list-prefix op (`reverse`/`join`/`map`/…, via
/// [`is_listop`]) or a value-producing named unary (`uc`/`lc`/`item`/`splice`/…).
///
/// Used so a builtin/named-unary bareword immediately followed by another builtin
/// call nests as a call argument (`item reverse 1,2,3` => `item(reverse(1,2,3))`,
/// `uc reverse "ab","cd"`) instead of misparsing the inner word as a user-defined
/// infix operator in the precedence loop.
pub fn next_word_is_builtin_term_op(input: &str) -> bool {
    let first = match input.chars().next() {
        Some(c) => c,
        None => return false,
    };
    if !(first.is_alphabetic() || first == '_') {
        return false;
    }
    let mut end = first.len_utf8();
    for ch in input[end..].chars() {
        if ch.is_alphanumeric() || ch == '_' || ch == '-' {
            end += ch.len_utf8();
        } else {
            break;
        }
    }
    let word = &input[..end];
    is_listop(word) || is_named_unary_builtin(word)
}

/// A value-producing named unary builtin (`uc`, `trim`, `ord`, ...): it takes
/// one term as its argument and is not a list operator.
// Cost: O(1) over a fixed word list.
pub fn is_named_unary_builtin(word: &str) -> bool {
    matches!(
        word,
        "splice"
            | "item"
            | "uc"
            | "lc"
            | "tc"
            | "tclc"
            | "fc"
            | "wordcase"
            | "flip"
            | "chop"
            | "chomp"
            | "trim"
            | "trim-leading"
            | "trim-trailing"
            | "ord"
            | "ords"
            | "chr"
            | "chrs"
            | "chars"
            | "defined"
    )
}

/// Check if `input` begins with a bareword fat-arrow pair: `key => value`
/// (an identifier, then optional whitespace, then `=>` but not `==>`). Such a
/// construct is unambiguously a `Pair` literal, so a preceding bareword listop
/// takes it as an argument: `samewith key => $v` is `samewith(key => $v)`, not
/// `samewith` followed by a stray pair. Quoted-string keys (`"key" => ...`)
/// already start with a term-start character and need no special handling.
pub fn next_is_bareword_fat_arrow_pair(input: &str) -> bool {
    let first = match input.chars().next() {
        Some(c) => c,
        None => return false,
    };
    if !(first.is_alphabetic() || first == '_') {
        return false;
    }
    let mut end = first.len_utf8();
    for ch in input[end..].chars() {
        if ch.is_alphanumeric() || ch == '_' || ch == '-' {
            end += ch.len_utf8();
        } else {
            break;
        }
    }
    input[end..].quotes_word_before()
}

/// Check if `input` begins with a plain bareword identifier that a preceding
/// undeclared bareword listop candidate should gobble as an argument. In Raku,
/// an undeclared identifier followed by whitespace and another bareword term is
/// a list-op call: `color White` parses as `color(White)` (both are then
/// reported as undeclared at the semantic stage, exactly as raku does). mutsu
/// already gobbles `$`/`@`/`%`/digit/quoted arguments after such a head; this
/// closes the plain-bareword gap so the call parses structurally instead of
/// failing with "Confused" inside parens / colonpairs (`:fill-color(color White)`).
///
/// The following word is only a term argument when it is not itself an infix
/// operator or a statement keyword — `foo eqv bar`, `foo and bar`, `foo x 3`
/// must keep their infix reading, so those words are excluded.
pub fn next_word_is_listop_bareword_arg(input: &str) -> bool {
    let first = match input.chars().next() {
        Some(c) => c,
        None => return false,
    };
    if !(first.is_alphabetic() || first == '_') {
        return false;
    }
    let mut end = first.len_utf8();
    for ch in input[end..].chars() {
        if ch.is_alphanumeric() || ch == '_' || ch == '-' {
            end += ch.len_utf8();
        } else {
            break;
        }
    }
    let word = &input[..end];
    // A word that can act as an infix operator or a statement keyword must be
    // left for the surrounding parser rather than gobbled as an argument.
    if is_infix_word_op(word) || is_keyword(word) || is_meta_infix_word(word) {
        return false;
    }
    // Additional lowercase word infixes / declarators / control words not
    // covered by `is_infix_word_op` / `is_keyword` (see `custom_infix.rs`).
    !matches!(
        word,
        "eqv" | "o"
            | "xor"
            | "as"
            | "of"
            | "where"
            | "is"
            | "temp"
            | "state"
            | "unicmp"
            | "coll"
            | "leg"
            | "andthen"
            | "orelse"
            | "notandthen"
            | "method"
            | "grammar"
            | "package"
            | "token"
            | "rule"
            | "multi"
            | "proto"
            | "constant"
            | "enum"
            | "subset"
            | "unit"
            | "fail"
            | "start"
            // Phasers (`DOC INIT { ... }`, `BEGIN { ... }`): the following
            // phaser keyword introduces a block, not a listop argument.
            | "BEGIN"
            | "CHECK"
            | "INIT"
            | "END"
            | "ENTER"
            | "LEAVE"
            | "KEEP"
            | "UNDO"
            | "FIRST"
            | "NEXT"
            | "LAST"
            | "PRE"
            | "POST"
            | "QUIT"
            | "CLOSE"
            | "DOC"
            | "COMPOSE"
    )
}

/// Whether `word` is a metaoperator letter over a word infix (`Xorelse`,
/// `Zand`, `Rmax`).
// Cost: O(k), k = length of `word`.
fn is_meta_infix_word(word: &str) -> bool {
    let base = word.trim_start_matches(['R', 'X', 'Z']);
    base.len() < word.len()
        && !base.is_empty()
        && (is_infix_word_op(base) || matches!(base, "xor" | "eqv" | "minmax"))
}

/// Check if a name is an infix word operator (should not be treated as a listop call).
pub fn is_infix_word_op(name: &str) -> bool {
    // Infix vocabulary entries have their own position-specific map. This is
    // important when a localized spelling is also used by another category,
    // such as JA's `と` (`infix-and` and `modifier-with`): the generic
    // canonical map cannot express which grammar position is being checked.
    if let Some((canonical, length)) = crate::parser::stmt::simple::l10n_match_infix(name)
        && length == name.len()
    {
        return is_infix_word_op(&canonical);
    }
    if let Some(canonical) = crate::parser::stmt::simple::l10n_canonical_keyword(name) {
        return is_infix_word_op(&canonical);
    }
    matches!(
        name,
        "Z" | "X"
            | "R"
            | "x"
            | "xx"
            | "eq"
            | "ne"
            | "lt"
            | "gt"
            | "le"
            | "ge"
            | "cmp"
            | "coll"
            | "unicmp"
            | "leg"
            | "and"
            | "or"
            | "not"
            | "div"
            | "mod"
            | "gcd"
            | "lcm"
            | "but"
            | "does"
            | "min"
            | "max"
            | "ff"
            | "fff"
            | "before"
            | "after"
            | "andthen"
            | "orelse"
            | "notandthen"
    )
}

/// Whether `input` opens with `min`, `max` or `minmax` as a whole word that is
/// not a pair key: the infixes that are routine names as well.
// Cost: O(1).
pub fn starts_with_extrema_infix(input: &str) -> bool {
    ["minmax", "min", "max"].iter().any(|word| {
        input.strip_prefix(word).is_some_and(|rest| {
            !rest.starts_with(|c: char| c.is_alphanumeric() || matches!(c, '_' | '-' | '\'' | '('))
                && !rest.quotes_word_before()
        })
    })
}

const STMT_MODIFIERS: [&str; 9] = [
    "if", "unless", "for", "while", "until", "given", "when", "with", "without",
];

/// Check if input starts with a statement modifier keyword.
pub fn is_stmt_modifier_ahead(input: &str) -> bool {
    // `ws`, not `trim_start`: a comment is whitespace too, and an *embedded*
    // one can sit between a statement's last argument and its modifier —
    // `self.set-from-file: $!browser, #`[ $.debug ] unless $driver;`
    // (WebDriver2). Trimming only spaces left the comment in front of the
    // keyword, so the argument parser tried to read `unless $driver` as one
    // more argument.
    let input = crate::parser::helpers::ws(input).map_or(input, |(r, ())| r);
    // In a program of another language the word is that language's
    // (`salir si $n == 3` with L10N::ES).
    if crate::parser::stmt::simple::l10n_active()
        && let Ok((rest, word)) = crate::parser::stmt::ident_pub(input)
        && !rest.starts_with('(')
        && crate::parser::stmt::simple::l10n_canonical_keyword(&word)
            .is_some_and(|word| STMT_MODIFIERS.contains(&word.as_str()))
    {
        return true;
    }
    // `with` / `without` too: `output-w with $w-first;` (Compress::LZString).
    // A modifier word followed by `=>` is a pair key (`foo with => 1`), and
    // one glued to a paren is a sub call (`foo with(1)`).
    for kw in &STMT_MODIFIERS {
        if input.starts_with(kw)
            && !input
                .as_bytes()
                .get(kw.len())
                .is_some_and(|&c| c.is_ascii_alphanumeric() || matches!(c, b'_' | b'-' | b'('))
            && !input[kw.len()..].quotes_word_before()
            && !crate::parser::stmt::modifier::calls_sub_named_like_keyword(kw, input)
        {
            return true;
        }
    }
    false
}

/// Check if input starts with unspace (`\`) followed by a postfix operator.
/// This prevents `foo\.method` from being parsed as `foo(\(.method))`.
pub fn is_unspace_before_postfix(input: &str) -> bool {
    if !input.starts_with('\\') {
        return false;
    }
    let scan = consume_unspace(input);
    if std::ptr::eq(scan, input) {
        return false;
    }
    // Check if what follows is a postfix operator
    (scan.starts_with('.') && !scan.starts_with(".."))
        || scan.starts_with('(')
        || scan.starts_with('[')
        || scan.starts_with('{')
        || scan.starts_with("++")
        || scan.starts_with("--")
}

pub fn is_require_terminator(input: &str) -> bool {
    let trimmed = input.trim_start();
    trimmed.is_empty()
        || trimmed.starts_with(';')
        || trimmed.starts_with('}')
        || trimmed.starts_with(')')
        || trimmed.starts_with(']')
        || is_stmt_modifier_ahead(trimmed)
}

/// Given input beginning with `(`, return the balanced parenthesised group
/// including the surrounding parens (e.g. `(&)` from `(&) extra`), or None if
/// unbalanced. Used to render the offending text in an X::Syntax::Adverb error.
pub fn balanced_paren_text(input: &str) -> Option<String> {
    let bytes = input.as_bytes();
    if bytes.first() != Some(&b'(') {
        return None;
    }
    let mut depth = 0usize;
    for (idx, &b) in bytes.iter().enumerate() {
        match b {
            b'(' => depth += 1,
            b')' => {
                depth -= 1;
                if depth == 0 {
                    return Some(input[..=idx].to_string());
                }
            }
            _ => {}
        }
    }
    None
}

/// Given input beginning with `(`, skip the balanced parenthesised group and
/// return true if the next non-whitespace character is `{` (the start of a
/// block). Used to distinguish `if() {}` (keyword-as-function) from `if(5)`
/// (undeclared routine). A simple paren-depth counter is sufficient here.
pub fn parens_then_block(input: &str) -> bool {
    let bytes = input.as_bytes();
    debug_assert_eq!(bytes.first(), Some(&b'('));
    let mut depth = 0usize;
    let mut idx = 0usize;
    while idx < bytes.len() {
        match bytes[idx] {
            b'(' => depth += 1,
            b')' => {
                depth -= 1;
                if depth == 0 {
                    idx += 1;
                    break;
                }
            }
            _ => {}
        }
        idx += 1;
    }
    if depth != 0 {
        return false;
    }
    input[idx..].trim_start().starts_with('{')
}

/// Build the X::Comp::Group error for a statement-control keyword used as a
/// function call in front of a block (`if() {}`). The group's sorrow is an
/// X::Syntax::KeywordAsFunction instance carrying the offending word, and its
/// panic is the block nothing takes.
// Cost: O(1).
pub fn keyword_as_function_error(word: &str) -> PError {
    use crate::ast::compile_error::{CompileError, ErrAttr};
    let sorry = format!(
        "The word '{word}' is interpreted as a '{word}()' function call. \
         Please use whitespace instead of parentheses."
    );
    let sorrow = CompileError::make_exception(
        "X::Syntax::KeywordAsFunction",
        &[
            ("word", ErrAttr::str(word.to_string())),
            ("needparens", ErrAttr::truth(false)),
            ("message", ErrAttr::str(sorry.clone())),
        ],
    );
    let stray = "Unexpected block in infix position (two terms in a row)";
    let panic = CompileError::make_exception(
        "X::Comp::AdHoc",
        &[
            ("payload", ErrAttr::str(stray.to_string())),
            ("message", ErrAttr::str(stray.to_string())),
        ],
    );
    let msg = format!("{sorry}\n{stray}");
    let exception = CompileError::make_comp_group(msg.clone(), Some(panic), vec![sorrow], vec![]);
    PError::fatal_with_exception(msg, Box::new(exception))
}

/// Whether `input` is a statement prefix with a `use`, `no` or `need`
/// statement behind it (`eager use Test`).
// Cost: O(w), w = white space after the prefix.
pub fn prefixes_scope_statement(input: &str) -> bool {
    ["lazy", "eager", "hyper", "race"]
        .iter()
        .any(|word| keyword(word, input).is_some_and(starts_scope_statement))
}

/// Whether white space and then a `use`, `no` or `need` statement follow.
// Cost: O(w), w = white space.
pub fn starts_scope_statement(input: &str) -> bool {
    ws1(input).is_ok_and(|(statement, _)| {
        ["use", "no", "need"]
            .iter()
            .any(|word| keyword(word, statement).is_some_and(|after| ws1(after).is_ok()))
    })
}
