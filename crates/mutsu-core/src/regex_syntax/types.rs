//! Data types for the regex engine — the parsed-pattern representation
//! (`RegexPattern`/`RegexToken`/`RegexAtom`/…) and the character-class model
//! (`CharClass`/`ClassItem`). The capture types (`RegexCaptures`, `CapNode`,
//! `PosSlot`, …) live in `value::regex_caps` and are re-exported here.
//!
//! Derived memos: `derived`; the matcher's caches: `runtime::regex::regex_engine_caches`.

pub use crate::value::regex_caps::{
    CapNode, OuterBackrefCaps, PosSlot, QuantifiedCaptureEntry, RegexCaptures, RegexVarMap,
    SILENT_ACTION_MARKER_PREFIX,
};
use std::sync::Arc;

pub use super::derived::PatternDerived;

#[derive(Clone)]
pub struct RegexPattern {
    pub syntax: RegexPatternSyntax,
    /// Runtime analyses are shared across clones of the same parsed node.
    pub derived: Arc<PatternDerived>,
}

/// The structural fields of one parsed regex node. Nested atoms may contain
/// their own pattern nodes and matcher caches.
#[derive(Clone, serde::Serialize, serde::Deserialize)]
pub struct RegexPatternSyntax {
    pub tokens: Vec<RegexToken>,
    pub anchor_start: bool,
    pub anchor_end: bool,
    pub ignore_case: bool,
    pub ignore_mark: bool,
    /// This level keeps marks exact inside an enclosing `:m` pattern.
    pub exact_mark: bool,
}

impl std::ops::Deref for RegexPattern {
    type Target = RegexPatternSyntax;

    fn deref(&self) -> &Self::Target {
        &self.syntax
    }
}

impl std::ops::DerefMut for RegexPattern {
    fn deref_mut(&mut self) -> &mut Self::Target {
        &mut self.syntax
    }
}

impl RegexPattern {
    /// A pattern level of `syntax`, its `:i` literals ready to be compared as
    /// texts ([`super::case_runs`]).
    // Cost: O(t), t = the literal text of a `:i` level; O(1) otherwise.
    pub fn from_syntax(mut syntax: RegexPatternSyntax) -> Self {
        super::case_runs::join_case_runs(&mut syntax);
        Self {
            syntax,
            derived: Default::default(),
        }
    }

    /// The unanchored pattern that matches `tokens` one after the other.
    // Cost: as `from_syntax`.
    pub fn of_tokens(tokens: Vec<RegexToken>, ignore_case: bool, ignore_mark: bool) -> Self {
        Self::from_syntax(RegexPatternSyntax {
            tokens,
            anchor_start: false,
            anchor_end: false,
            ignore_case,
            ignore_mark,
            exact_mark: false,
        })
    }
}

impl RegexPattern {
    /// `pattern` as the single capture-isolated group a `<$x>` call matches
    /// it through: the group's captures stay its own instead of merging into
    /// the caller's level. Built once per pattern, so a cached parse enters
    /// the same compiled program on every match.
    // Cost: O(1) after the first call; the first clones the pattern's tokens.
    pub fn capture_isolated(pattern: &Arc<RegexPattern>) -> Arc<RegexPattern> {
        Arc::clone(pattern.derived.capture_isolated.get_or_init(|| {
            Arc::new(Self::single_token(RegexAtom::CaptureIsolatedGroup(
                (**pattern).clone(),
            )))
        }))
    }

    /// A pattern of the one plain (unquantified, uncaptured) token `atom`.
    // Cost: O(1).
    pub fn single_token(atom: RegexAtom) -> RegexPattern {
        RegexPattern::of_tokens(vec![RegexToken::new(atom)], false, false)
    }
}

#[derive(Clone, serde::Serialize, serde::Deserialize)]
pub struct RegexToken {
    pub atom: RegexAtom,
    pub quant: RegexQuant,
    pub named_capture: Option<String>,
    /// Secondary named capture for capturing subrule aliases like `$<alias>=<builtin_class>`.
    /// When set, the matched text is also stored under this name (the original rule name).
    pub secondary_named_capture: Option<String>,
    /// Hash aliasing: `%<name>=(...)` captures build a hash
    pub hash_capture: Option<String>,
    /// Array-sigil capture alias (`@<name>=(...)`): forces the named capture
    /// into list context, so even a single (non-quantified) match yields a
    /// one-element List rather than a bare Match. Mirrors Raku's `@`-sigil
    /// declaration semantics for hypothetical capture variables.
    pub force_list_capture: bool,
    pub ratchet: bool,
    /// Frugal (non-greedy) quantifier modifier: `*?`, `+?`, `??`
    pub frugal: bool,
    /// Separator for `%` / `%%` quantifiers, e.g. `<thing> +% ','`. When present,
    /// the quantified atom is matched with `separator.atom` interleaved between
    /// iterations. `allow_trailing` is true for `%%` (an optional trailing
    /// separator is permitted). The separator's own captures are appended as
    /// positional/named captures after the main atom's, matching Raku semantics.
    pub separator: Option<Box<RegexSeparatorSpec>>,
    /// ADR-0022 Slice 5: true when this token's `RegexAtom::Literal` char
    /// came from interpolating a *non-constant* runtime variable's value
    /// into the pattern text (`interpolate_regex_scalars`), as opposed to a
    /// literal character written directly in the source or interpolated
    /// from a `constant`-declared value (which Rakudo inlines at compile
    /// time and so still participates in LTM ranking like a hand-written
    /// literal — ADR-0022 §2's "non-constant `$var` interpolation" row).
    /// `ltm_atom_mode`'s callers and `regex_ltm_litend` treat a token with this
    /// set as a `Terminate` stopper: it neither extends the declarative
    /// prefix nor contributes to litlen. Always `false` outside
    /// `LTM_DECLARATIVE_MODE` measurement — it does not affect ordinary
    /// matching at all.
    pub from_runtime_interpolation: bool,
    /// True when this token's named capture comes from a subrule CALL (a
    /// builtin subrule such as `<alpha>` or `<after x>`, bare or under a
    /// sigil alias `$<a>=<alpha>`), not from a user alias on a plain atom
    /// (`$<x>=<[cd]>`). A call that a `?` skips never ran, so it publishes
    /// no capture; an aliased plain atom still renders an empty Match
    /// (#9212).
    pub subrule_call_capture: bool,
    /// True for the `$<sym>` capture a proto-token candidate's `<sym>`
    /// expands to. Unlike a written `$<name>=[...]` alias, it keeps the
    /// literal's LTM `litlen` credit, as rakudo's `<sym>` subcapture does
    /// (#20876).
    pub sym_literal_capture: bool,
    /// True for a term written with a backtracking mark of its own (`a*!`,
    /// `a*?`, `[a*]:!`): a `:` after a group around it leaves it alone.
    pub keeps_backtracking: bool,
}

impl RegexToken {
    /// `atom` matched exactly once, with no capture alias, separator or
    /// backtracking modifier.
    // Cost: O(1).
    pub fn new(atom: RegexAtom) -> Self {
        RegexToken {
            atom,
            quant: RegexQuant::One,
            named_capture: None,
            secondary_named_capture: None,
            hash_capture: None,
            force_list_capture: false,
            ratchet: false,
            frugal: false,
            separator: None,
            from_runtime_interpolation: false,
            subrule_call_capture: false,
            sym_literal_capture: false,
            keeps_backtracking: false,
        }
    }
}

#[derive(Clone, serde::Serialize, serde::Deserialize)]
pub struct RegexSeparatorSpec {
    /// The separator sub-pattern (matched between iterations). Holding a full
    /// pattern preserves named captures, quantifiers, and other structure of
    /// complex separators such as `$<delim>=<[a..z]>*`.
    pub pattern: RegexPattern,
    pub allow_trailing: bool,
}

/// A `<subrule>` atom's written text, with its parsed lookup spec memoized
/// alongside it.
///
/// The spec (silent/token flavour, alias, interned names, argument
/// expressions) is a pure function of the text, and the text is fixed once the
/// pattern is parsed — but the matcher asked for it per *call*, through a
/// process-wide `text -> spec` map: 113,480 probes and 1.35% of a 60-row
/// YAMLish parse, all of them re-deriving what one node had already answered
/// ([#7576](https://github.com/tokuhirom/mutsu/issues/7576)). Answering it from
/// the node costs one already-initialized `OnceLock` read.
///
/// The first read still goes through
/// `Interpreter::parse_named_regex_lookup_spec`,
/// so two atoms spelled the same share one `Arc` exactly as before.
#[derive(Clone, Default)]
pub struct NamedAtom {
    text: String,
    spec: std::sync::OnceLock<Arc<crate::regex_named_lookup::NamedRegexLookupSpec>>,
}

impl NamedAtom {
    /// This atom's parsed lookup spec, derived once.
    #[inline]
    pub fn spec(&self) -> &Arc<crate::regex_named_lookup::NamedRegexLookupSpec> {
        self.spec
            .get_or_init(|| crate::regex_named_lookup::parse_named_regex_lookup_spec(&self.text))
    }
}

impl From<String> for NamedAtom {
    fn from(text: String) -> Self {
        NamedAtom {
            text,
            spec: std::sync::OnceLock::new(),
        }
    }
}

impl From<&str> for NamedAtom {
    fn from(text: &str) -> Self {
        NamedAtom::from(text.to_string())
    }
}

impl std::ops::Deref for NamedAtom {
    type Target = str;

    #[inline]
    fn deref(&self) -> &str {
        &self.text
    }
}

impl std::fmt::Display for NamedAtom {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(&self.text)
    }
}

impl PartialEq<str> for NamedAtom {
    fn eq(&self, other: &str) -> bool {
        self.text == other
    }
}

impl PartialEq<&str> for NamedAtom {
    fn eq(&self, other: &&str) -> bool {
        self.text == *other
    }
}

#[derive(Clone, serde::Serialize, serde::Deserialize)]
pub enum RegexAtom {
    Literal(char),
    /// A literal *grapheme* that spans more than one codepoint, e.g. the
    /// Devanagari cluster `क्ष` (`क` U+0915, virama U+094D, `ष` U+0937) or a
    /// base character followed by combining marks that NFC cannot compose
    /// away. Raku's regex grammar works on graphemes, so such a cluster is a
    /// single atom: the tokenizer's per-codepoint scan is re-joined by
    /// `merge_grapheme_literal_tokens`, and matching it consumes the whole
    /// grapheme rather than its leading codepoint.
    LiteralGrapheme(Box<str>),
    Named(NamedAtom),
    Any,
    CharClass(CharClass),
    /// `<.ws>` — Raku's word-boundary-aware whitespace rule:
    /// requires `\s+` between word characters, `\s*` otherwise.
    WsRule,
    Newline,
    NotNewline,
    Group(RegexPattern),
    CaptureGroup(RegexPattern),
    /// A capture-isolated sub-match: matches `RegexPattern` exactly like
    /// `Group` (its own nested captures resolve normally, so a
    /// backreference WITHIN it to its OWN capture still works), but its
    /// positional/named captures are never merged into the caller's numbering
    /// — the caller sees only the matched extent, like a discarded `Match`
    /// object. Used for the `<$var>` / bare-`$var` / `<@var>`-alternation
    /// "stored Regex value" family: Raku gives such a sub-match its own
    /// discarded `Match`, so its captures must not leak into the outer `$/`
    /// (see `todo/tickets/stored-regex-loses-its-defining-scope-lexicals.md`
    /// bug 2, and the Cro::HTTP `http-request-serializer.rakutest` boundary
    /// pattern that needs the INTERNAL backreference to keep working, ruling
    /// out plain capture erasure).
    CaptureIsolatedGroup(RegexPattern),
    /// [`RegexAtom::CaptureIsolatedGroup`], but the interpolated value was
    /// itself a closure (its pattern embeds `@(...)`/`$(...)`/`{...}` code —
    /// [`Value::RegexCaptured`](crate::value::Value::RegexCaptured)): `scope` is the lexical scope that code
    /// closed over, snapshotted at the point the *inner* regex literal was
    /// evaluated. A `<$re>` reference resolves `$re`'s value at the OUTER
    /// pattern's parse time and splices its pattern text in — so without
    /// this, the embedded code would resolve its free variables against
    /// whatever happens to be live at the outer match site instead of the
    /// scope it actually closed over (issue #8951). The match-time execution
    /// sites install `scope` into `env` for the duration of this atom's
    /// match, exactly like
    /// `Interpreter::install_regex_closure_scope` does for
    /// a `RegexCaptured` matched directly.
    #[serde(
        serialize_with = "refuse_scoped_group",
        deserialize_with = "refuse_scoped_group_de"
    )]
    CaptureIsolatedGroupScoped(RegexPattern, Arc<crate::value::ValueMap>),
    Alternation(Vec<RegexPattern>),
    SequentialAlternation(Vec<RegexPattern>),
    /// Conjunction: all branches must match at the same position; longest match wins
    Conjunction(Vec<RegexPattern>),
    ZeroWidth,
    CodeAssertion {
        code: String,
        negated: bool,
        is_assertion: bool,
        /// Parser-produced code bodies can bypass the string reparse while
        /// retaining the same inline execution path as legacy regex values.
        body: Option<std::sync::Arc<Vec<crate::ast::Stmt>>>,
        /// Stable carrier-compile cache key for a parser-produced body.
        /// Process-local: a decoded plan mints a fresh one (ADR-17640 §2.3).
        #[serde(with = "code_cache_id_codec")]
        code_cache_id: u64,
    },
    /// `<{ code }>` — closure interpolation: evaluate code and match result as regex
    ClosureInterpolation {
        code: String,
        /// Parser-produced bodies avoid reparsing the source string while
        /// retaining the existing scratch-interpreter execution model.
        body: Option<std::sync::Arc<Vec<crate::ast::Stmt>>>,
        /// The atom stands under `:ignoremark`, which holds for a string the
        /// code answers.
        markless: bool,
    },
    UnicodeProp {
        name: String,
        negated: bool,
        args: Option<String>,
    },
    UnicodePropAssert {
        name: String,
        negated: bool,
    }, // zero-width assertion
    CaptureStartMarker,
    CaptureEndMarker,
    /// `:my $var = expr;` — variable declaration inside a regex
    VarDecl {
        code: String,
    },
    /// Combined character class: <+ xdigit - lower>, matches positive AND NOT negative
    CompositeClass {
        positive: Vec<ClassItem>,
        negative: Vec<ClassItem>,
    },
    /// Lookaround assertion: <?before pattern>, <!before pattern>,
    /// <?after pattern>, <!after pattern>
    Lookaround {
        pattern: RegexPattern,
        negated: bool,
        is_behind: bool,
    },
    /// `<<` or `«` — left word boundary assertion (zero-width)
    LeftWordBoundary,
    /// `>>` or `»` — right word boundary assertion (zero-width)
    RightWordBoundary,
    /// `<?wb>` (word boundary) / `<!wb>` (not a word boundary) — zero-width
    /// assertion at a transition between a word char and a non-word char (either
    /// direction), i.e. `<<` or `>>`.
    WordBoundary {
        negated: bool,
    },
    /// `<?ww>` (within word) / `<!ww>` (not within word) — zero-width assertion
    /// that the position sits *between two word characters*. Unlike
    /// [`RegexAtom::WordBoundary`] this is not the negation of a boundary: both
    /// are false in the middle of a run of non-word characters, because a
    /// position outside the string counts as non-word for either test.
    WithinWord {
        negated: bool,
    },
    /// `^^` — start of line assertion (zero-width)
    StartOfLine,
    /// `$$` — end of line assertion (zero-width)
    EndOfLine,
    /// A mid-pattern `$` — end of *string* assertion (zero-width). Raku's `$` is
    /// always end-of-string; only `$$` is end-of-line. A trailing `$` sets the
    /// pattern's `anchor_end` instead; this atom covers a `$` that is followed by
    /// something else (`^ .* $ { make … }`).
    EndOfString,
    /// A mid-pattern `^` — start-of-string assertion (zero-width). A leading `^`
    /// sets `anchor_start` instead; this atom covers a `^` after another atom
    /// (`z ^ abc`), which can only match at position 0.
    StartOfString,
    /// `$0`, `$1`, etc. — backreference to positional capture group
    Backref(usize),
    /// `$<name>` — backreference to named capture group
    NamedBackref(String),
    /// Bare `$name` interpolating an in-regex `:my $name …` lexical: a match-time
    /// interpolation of the variable's string value as a literal. The value is
    /// read from `caps.regex_vars` (falling back to `env`) when the atom is
    /// matched, so it reflects assignments made earlier in the same match (e.g.
    /// a captured indentation string). Distinct from `NamedBackref` (which reads
    /// a capture) and from pre-substituted outer-scope `$var` interpolation.
    VarInterp(String),
    /// [`Self::VarInterp`] inside a `:m` pattern whose marks were stripped
    /// (`strip_marks_pattern`): the value's literal compares base characters
    /// against the mark-stripped subject.
    VarInterpMarkless(String),
    /// `<$name>` on a name the pattern declared (an in-regex `:my $name`, a
    /// hoisted leading `:my`, or a rule's runtime parameter): the assertion
    /// form of [`RegexAtom::VarInterp`]. The value is read when the atom is
    /// matched, as for `VarInterp`, but interpolated as `<$x>` is: a `Str`
    /// is parsed as a regex rather than matched literally, a `Regex` is
    /// entered, and the callee's captures stay its own (#13029).
    VarAssertion(String),
    /// A `$( code )` / `@( code )` contextualizer interpolation — or a
    /// `"…$x.meth()…"` method-call chain inside a double-quoted atom, which
    /// the interpolation pre-pass rewrites to `$( $x.meth() )` — evaluated
    /// when the atom is matched, on the running interpreter (#10157). The
    /// scalar form (`list: false`) matches the result's string value
    /// literally; the list form matches an alternation over the elements
    /// (a `Regex` element as a sub-regex, anything else literally). Opaque
    /// to every static analysis, like [`RegexAtom::VarInterp`]: Rakudo
    /// compiles the atom to code, which ends a declarative prefix (ADR-0046
    /// probe Q).
    CodeInterp {
        code: Box<str>,
        list: bool,
        /// The assertion form `<$( code )>` / `<@( code )>`: a non-`Regex`
        /// result is parsed as regex source, as `<$x>` / `<@x>` do, instead of
        /// matched literally.
        as_regex: bool,
        /// As for [`RegexAtom::ClosureInterpolation`].
        markless: bool,
    },
    /// A double-quoted atom (`"x @a[0]"`) the compiler lowered to a qq
    /// thunk (`crate::regex_qq_atoms`) whose result was not installed when
    /// the pattern was parsed: a `<$re>`-interpolated regex (its scope is
    /// installed only when the atom is matched, by
    /// [`RegexAtom::CaptureIsolatedGroupScoped`]) or a rule body parsed
    /// outside its resolve-and-match window (`regex_qq_token_scope`). At
    /// match time the thunk's string result is read from `env` under `key`
    /// (a `MetaNs::RegexQq` key) and matched literally; with no result there
    /// (the atom was never lowered, or its thunk threw) `fallback`, the
    /// atom's text-scan reading, is matched instead. Opaque to every static
    /// analysis, like [`RegexAtom::VarInterp`] — Rakudo compiles the atom to
    /// code, which ends a declarative prefix.
    QqInterp {
        key: crate::symbol::Symbol,
        fallback: Box<RegexPattern>,
    },
    /// `<?same>` / `<!same>` — zero-width assertion: adjacent chars are same/different
    SameAssertion {
        negated: bool,
    },
    /// `<at(N)>` (also `<.at(N)>`, `<?at(N)>`) — zero-width assertion: match
    /// at position N; `<!at(N)>` (negated) matches anywhere else.
    AtPosition(usize, bool),
    /// `<~~>` — recursive self-match: match the *enclosing* regex (or, inside a
    /// grammar token/rule, that rule's body) again at the current position. The
    /// payload is the enclosing pattern's source text, which the match-time
    /// parse cache turns straight back into the same shared tree. Like the
    /// `<$var>` sub-match family, the recursive invocation gets its own
    /// discarded `Match`, so its captures do not leak into the caller's `$/`.
    RecurseSelf(Box<str>),
    /// Internal marker used while rewriting `left ~ goal inner`.
    TildeMarker,
    /// Goal matching produced by `~`: match `inner` first, then `goal`,
    /// but preserve capture order as written (`goal` before `inner`).
    GoalMatch {
        goal: RegexPattern,
        inner: RegexPattern,
        goal_text: String,
    },
}

#[derive(Clone, serde::Serialize, serde::Deserialize)]
pub enum RegexQuant {
    One,
    ZeroOrMore,
    OneOrMore,
    ZeroOrOne,
    /// `** min..max` — repeat exactly min to max times (max=None means unbounded)
    Repeat(usize, Option<usize>),
    /// `** {code}` — repeat count determined at runtime by evaluating code block
    RepeatCode(String),
}

#[derive(Clone, serde::Serialize, serde::Deserialize)]
pub struct CharClass {
    pub negated: bool,
    pub items: Vec<ClassItem>,
}

#[derive(Clone, serde::Serialize, serde::Deserialize)]
pub enum ClassItem {
    Range(char, char),
    Char(char),
    /// `\n` as the logical newline class, distinct from the raw LF scalar
    /// produced by `\x[0A]` or an explicit range endpoint.
    Newline,
    /// Metadata on a class derived for `:ignoremark`. The matcher keeps the
    /// base codepoint of a CRLF grapheme for these classes, as Rakudo does.
    IgnoreMarkDerived,
    /// A class entry that is one grapheme but several codepoints, such as
    /// `<[क्ष]>` or the `\c[LATIN CAPITAL LETTER A WITH HOOK ABOVE,HEBREW POINT
    /// HIRIQ]` spelling of the same thing.
    ///
    /// A class matches a whole grapheme, so such an entry has to survive as one
    /// item: stored as its separate codepoints it could only match by starting
    /// inside the cluster, which is not a position any atom may start at. NFC
    /// collapses many base-plus-mark sequences to a single `char`, and those
    /// stay [`ClassItem::Char`]; this variant is for the ones it does not.
    ///
    /// It is a legal class *entry* but not a legal range *endpoint* — `a..क्ष`
    /// is still rejected at parse time.
    Grapheme(Box<str>),
    /// The `.` any-character base of a character-class arithmetic expression
    /// (`<.-[a]-[b]>`, `<.-:letter-:digit>`): a positive item that matches every
    /// character. Raku's class arithmetic is not true set arithmetic — the
    /// positive and negative halves are accumulated separately and a character
    /// matches when it is in the positive half AND NOT in the negative half —
    /// so the universe has to survive as an *item*, not by collapsing the whole
    /// positive half (`<.-[a]+[1]>` still excludes `a`).
    Any,
    Digit,
    NegDigit,
    Word,
    NegWord,
    Space,
    NegSpace,
    HorizSpace,
    NegHorizSpace,
    VertSpace,
    NegVertSpace,
    NotNewline,
    NamedBuiltin(String),
    UnicodePropItem {
        name: String,
        negated: bool,
    },
}

// ----- serialization (ADR-17640 §2.3) ----------------------------------------
//
// A plan is plain data and is encoded by derive, with three exceptions written
// here: a pattern's runtime caches (`PatternDerived`) and a named atom's
// memoized spec start empty on decode; a code body's cache id is process-local
// and is minted again; and a scoped capture-isolated group, which holds a
// snapshot of a lexical scope, refuses to encode, which makes the whole plan
// unstorable.

impl serde::Serialize for RegexPattern {
    fn serialize<S: serde::Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        self.syntax.serialize(serializer)
    }
}

impl<'de> serde::Deserialize<'de> for RegexPattern {
    fn deserialize<D: serde::Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        RegexPatternSyntax::deserialize(deserializer).map(RegexPattern::from_syntax)
    }
}

impl serde::Serialize for NamedAtom {
    fn serialize<S: serde::Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        self.text.serialize(serializer)
    }
}

impl<'de> serde::Deserialize<'de> for NamedAtom {
    fn deserialize<D: serde::Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        String::deserialize(deserializer).map(NamedAtom::from)
    }
}

fn refuse_scoped_group<S: serde::Serializer>(
    _pattern: &RegexPattern,
    _scope: &Arc<crate::value::ValueMap>,
    _serializer: S,
) -> Result<S::Ok, S::Error> {
    Err(serde::ser::Error::custom(
        "a scoped capture-isolated group holds a lexical scope and is not stored",
    ))
}

fn refuse_scoped_group_de<'de, D: serde::Deserializer<'de>>(
    _deserializer: D,
) -> Result<(RegexPattern, Arc<crate::value::ValueMap>), D::Error> {
    Err(serde::de::Error::custom(
        "a scoped capture-isolated group is never stored",
    ))
}

/// `code_cache_id` is stored as whether it was set; a set one is minted again.
mod code_cache_id_codec {
    pub(super) fn serialize<S: serde::Serializer>(
        id: &u64,
        serializer: S,
    ) -> Result<S::Ok, S::Error> {
        serde::Serialize::serialize(&(*id != 0), serializer)
    }

    pub(super) fn deserialize<'de, D: serde::Deserializer<'de>>(
        deserializer: D,
    ) -> Result<u64, D::Error> {
        let set: bool = serde::Deserialize::deserialize(deserializer)?;
        Ok(if set {
            crate::value::next_instance_id()
        } else {
            0
        })
    }
}
