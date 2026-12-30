//! ADR-0016 P3: the shared, immutable match subject.
//!
//! A regex/grammar match runs against one `MatchTarget`, created at the
//! engine entry point and shared (two refcount bumps) by the accumulator,
//! the lazy `Match` tree, and every consumer that derives captured text.
//! Recorded spans (`from`, `to`) are absolute char indices into `chars`;
//! captured text is derived on demand via [`MatchTarget::span_str`] instead
//! of being stored per capture node.

use crate::symbol::Symbol;
use std::sync::Arc;
use std::sync::atomic::{AtomicU32, Ordering};

/// A mark-stripped view of one match subject. `stripped_to_original` maps
/// engine positions back to the original subject, while
/// `original_to_stripped` maps an original boundary into the derived space so
/// a scoped `:ignoremark` match can start at the right place without scanning
/// the map on every atom invocation.
pub struct StrippedMatchTarget {
    chars: Arc<[char]>,
    stripped_to_original: Arc<[usize]>,
    original_to_stripped: Arc<[usize]>,
    /// Stripping changed nothing: the stripped subject is the original, char
    /// for char.
    unchanged: bool,
}

impl StrippedMatchTarget {
    pub fn chars(&self) -> &[char] {
        &self.chars
    }

    pub fn stripped_to_original(&self, pos: usize) -> usize {
        self.stripped_to_original
            .get(pos)
            .copied()
            .unwrap_or_else(|| self.original_to_stripped.len().saturating_sub(1))
    }

    pub fn original_to_stripped(&self, pos: usize) -> usize {
        self.original_to_stripped
            .get(pos)
            .copied()
            .unwrap_or_else(|| self.original_to_stripped.last().copied().unwrap_or(0))
    }

    pub fn is_unchanged(&self) -> bool {
        self.unchanged
    }

    pub fn stripped_map(&self) -> &[usize] {
        &self.stripped_to_original
    }
}

/// The subject of a regex match: the same string in both the forms consumers
/// need. `text` answers `.orig` with an `Arc` bump; `chars` is the char-index
/// space every recorded span points into, sliced without re-collecting the
/// subject.
#[derive(Clone)]
pub struct MatchTarget {
    text: Arc<crate::value::StrBody>,
    chars: Arc<[char]>,
    /// Whole subject is ASCII: char index == byte index, so a span reads as
    /// a byte slice of `text` (a straight memcpy) instead of re-encoding
    /// chars one by one.
    ascii: bool,
    /// The per-engine-run state every clone of this target shares.
    run: Arc<RunState>,
}

/// What one engine run's targets share beyond the subject itself, in ONE
/// allocation: a target is built on every match attempt, hit or miss, and
/// these used to be two `Arc`s of their own.
struct RunState {
    /// The grammar class every cursor of this parse reports as its type, held
    /// as the interned `Symbol` id BIASED BY ONE so that 0 means "none" (a
    /// plain `Match`) — symbol id 0 is itself a legitimate symbol.
    ///
    /// In raku a `Grammar` IS a `Match` subclass and every cursor a parse mints
    /// — the top-level result AND every nested capture, including one produced
    /// by a token inherited from a parent grammar — is of the *invoked*
    /// grammar's type (`H.parse(...)<a>.^name` is `H`, not `G`). That is
    /// exactly a per-parse-run property, which is what a `MatchTarget` already
    /// is: one target per engine entry, shared by every node of the resulting
    /// tree.
    ///
    /// It lives in the shared [`RunState`] rather than in a plain field so
    /// the grammar entry point can stamp it on the finished result *after* the
    /// engine ran, with every already-cloned child target seeing the same
    /// value. Threading a class down through the regex engine instead would
    /// touch every matcher entry point for a value the engine never uses.
    cursor_class: AtomicU32,
    /// What `.orig` answers where it is not the text: the value a grammar was
    /// asked to parse (`G.parse(12)`).
    orig: std::sync::OnceLock<crate::value::Value>,
    /// The mark-stripped view, materialized once per subject on the first
    /// scoped `:ignoremark` use, then shared by every later one.
    stripped: StrippedSlot,
}

/// Where a run's mark-stripped view lives.
enum StrippedSlot {
    /// Built at most once for this run.
    Own(std::sync::OnceLock<StrippedMatchTarget>),
    /// Shared with the subject cache, so every run on a cached subject builds
    /// it at most once between them.
    Shared(Arc<std::sync::OnceLock<StrippedMatchTarget>>),
}

impl StrippedSlot {
    fn cell(&self) -> &std::sync::OnceLock<StrippedMatchTarget> {
        match self {
            StrippedSlot::Own(cell) => cell,
            StrippedSlot::Shared(cell) => cell,
        }
    }
}

impl RunState {
    fn new(stripped: StrippedSlot) -> Arc<Self> {
        Arc::new(RunState {
            cursor_class: AtomicU32::new(0),
            orig: std::sync::OnceLock::new(),
            stripped,
        })
    }
}

/// How many recently matched subjects [`MatchTarget::of_subject`] remembers.
const SUBJECT_CACHE_SLOTS: usize = 4;

/// Subjects shorter than this are copied on the spot rather than cached: the
/// copy is cheaper than a probe, and not holding a `Weak` keeps a short
/// accumulator on the in-place `~=` path (the same trade as
/// `builtins::grapheme_index`'s `CACHE_MIN_BYTES`).
const SUBJECT_CACHE_MIN_BYTES: usize = 256;

/// One remembered subject: the `Str` payload it was built from, held weakly,
/// and the derived forms built for it. The payload is never held strongly,
/// so a cached subject that is dropped frees its text at once.
struct CachedSubject {
    subject: std::sync::Weak<crate::value::StrBody>,
    /// `subject`'s byte pointer and length when it was cached. Compared
    /// against an incoming `&str` only after `subject` upgrades, so they name
    /// a live, immutable buffer (see [`MatchTarget::new`]).
    ptr: *const u8,
    len: usize,
    chars: Arc<[char]>,
    ascii: bool,
    stripped: Arc<std::sync::OnceLock<StrippedMatchTarget>>,
}

thread_local! {
    /// The subjects most recently primed by [`MatchTarget::of_subject`],
    /// most recent first.
    static SUBJECT_CACHE: std::cell::RefCell<Vec<CachedSubject>> =
        const { std::cell::RefCell::new(Vec::new()) };
}

thread_local! {
    /// The chars last built for a short `Str` payload (one under
    /// [`SUBJECT_CACHE_MIN_BYTES`]), keyed by the payload's allocation: see
    /// [`MatchTarget::of_short_subject`].
    static LAST_SHORT: std::cell::RefCell<Option<LastShort>> =
        const { std::cell::RefCell::new(None) };
}

/// The one short subject [`MatchTarget::of_short_subject`] remembers.
struct LastShort {
    /// The payload, held weakly: it never keeps the text alive, and while it
    /// exists the allocation it points at cannot be freed and reused by
    /// another payload.
    subject: std::sync::Weak<crate::value::StrBody>,
    chars: Arc<[char]>,
    ascii: bool,
}

thread_local! {
    /// The subject a regex entry point is matching right now, pinned by
    /// [`MatchTarget::pin_subject`] for the duration of one match so the
    /// engine's [`MatchTarget::new`] on its `&str` builds from the payload
    /// instead of copying it.
    static PINNED_SUBJECT: std::cell::RefCell<Option<Arc<crate::value::StrBody>>> =
        const { std::cell::RefCell::new(None) };
}

/// While alive, [`MatchTarget::new`] on exactly the pinned payload's `&str`
/// shares that payload as the target's text. Dropping it restores whatever
/// was pinned before, so nested matches (a code block's own `~~`) stack.
pub struct SubjectPin(Option<Arc<crate::value::StrBody>>);

impl Drop for SubjectPin {
    fn drop(&mut self) {
        let prev = self.0.take();
        PINNED_SUBJECT.with(|p| *p.borrow_mut() = prev);
    }
}

thread_local! {
    /// The grammar parses in progress on this thread, innermost last: each
    /// parse's subject (its buffer's address and length), its grammar class (a
    /// `Symbol` id) and the value parsed, unless that is a `Str`. See
    /// [`CursorClassScope`].
    static PARSE_CLASSES: std::cell::RefCell<Vec<ParseInProgress>> =
        const { std::cell::RefCell::new(Vec::new()) };
}

type ParseInProgress = (usize, usize, u32, Option<crate::value::Value>);

/// While alive, a [`MatchTarget`] built for the parse's own subject buffer is
/// stamped with the grammar's class from the start, so every cursor of the
/// parse -- including one a code block or a token's `.wrap` wrapper sees in
/// mid-parse -- reports the grammar's type, as in rakudo (#12943).
///
/// The subject is recognized by the address and length of the very `&str`
/// the parse matches; the scope holds them only as numbers, compared, never
/// dereferenced, while the parse's own `String` keeps that buffer alive. A
/// regex match inside the parse on any other string (an action's `$/.orig`,
/// a code block's `$s ~~ /x/`) is a different buffer and stays a plain
/// `Match`.
pub struct CursorClassScope(());

impl CursorClassScope {
    /// `orig` is the value parsed, where it is no `Str`: what the `.orig` of
    /// every cursor answers.
    // Cost: O(1).
    pub fn enter(subject: &str, class: Symbol, orig: Option<crate::value::Value>) -> Self {
        PARSE_CLASSES.with(|s| {
            s.borrow_mut()
                .push((subject.as_ptr() as usize, subject.len(), class.raw(), orig))
        });
        CursorClassScope(())
    }
}

impl Drop for CursorClassScope {
    fn drop(&mut self) {
        let ended = PARSE_CLASSES.with(|s| s.borrow_mut().pop());
        drop(ended);
    }
}

impl MatchTarget {
    /// Stamp the class of the innermost parse whose subject is `text`.
    // Cost: O(p), p = the grammar parses in progress on this thread.
    fn stamp_parse_class(self, text: &str) -> Self {
        let key = (text.as_ptr() as usize, text.len());
        let parse = PARSE_CLASSES.with(|s| {
            s.borrow()
                .iter()
                .rev()
                .find(|(ptr, len, ..)| (*ptr, *len) == key)
                .map(|(_, _, class, orig)| (*class, orig.clone()))
        });
        if let Some((class, orig)) = parse {
            self.set_cursor_class(Symbol::from_raw(class));
            if let Some(orig) = orig {
                let _ = self.run.orig.set(orig);
            }
        }
        self
    }

    /// The target for `text`, reusing the one already built for the same
    /// `Str` payload when an entry point primed it with
    /// [`MatchTarget::of_subject`].
    ///
    /// A hit is an identity test, never a content comparison: the cache holds
    /// each payload's `Weak<StrBody>`, and a remembered pointer is compared only
    /// after the `Weak` upgrades. A `Str` payload is never mutated behind a
    /// live `Weak` — the in-place append path (`str_appended_nfc`) uses
    /// `Arc::get_mut`, which refuses when a `Weak` exists and copies instead —
    /// so an equal pointer and length name exactly the bytes the target was
    /// built from. A `&str` that is not a primed payload misses and is copied, as
    /// before.
    // Cost: O(1) on a hit (a scan of SUBJECT_CACHE_SLOTS entries); O(n) on a
    // miss, n = chars of `text`, to copy and collect the subject; plus
    // O(p), p = grammar parses in progress (`stamp_parse_class`).
    pub fn new(text: &str) -> Self {
        let target = match Self::cached(text) {
            Some(hit) => hit,
            None => match Self::pinned(text) {
                Some(subject) => Self::of_short_subject(subject),
                None => Self::build(Arc::new(text.to_string().into())),
            },
        };
        target.stamp_parse_class(text)
    }

    /// Pin `subject` as the payload the next [`MatchTarget::new`] calls on its
    /// `&str` build from, until the returned guard drops. For a subject too
    /// short for the subject cache, this is what saves copying it into a
    /// fresh `String` and `Arc` on every match.
    // Cost: O(1).
    pub fn pin_subject(subject: &Arc<crate::value::StrBody>) -> SubjectPin {
        let prev = PINNED_SUBJECT.with(|p| p.borrow_mut().replace(Arc::clone(subject)));
        SubjectPin(prev)
    }

    /// The pinned payload, when `text` is exactly its bytes. An identity test,
    /// as in [`Self::cached`]: the pin holds a strong reference, so the
    /// payload cannot be mutated in place (`str_appended_nfc` needs it unique)
    /// and an equal pointer and length name the same bytes.
    // Cost: O(1).
    fn pinned(text: &str) -> Option<Arc<crate::value::StrBody>> {
        PINNED_SUBJECT.with(|p| {
            p.borrow()
                .as_ref()
                .filter(|s| s.as_ptr() == text.as_ptr() && s.len() == text.len())
                .map(Arc::clone)
        })
    }

    /// The target for a `Str` payload, built at most once while the payload
    /// stays among the last [`SUBJECT_CACHE_SLOTS`] subjects matched on this
    /// thread. Its `.orig` IS `subject` (a refcount bump, no copy), and every
    /// later [`MatchTarget::new`] on the same payload's `&str` shares it —
    /// that is what makes `$s ~~ /rx/` and a `.match(rx, :p($pos))` tokenizer
    /// loop O(1) setup per call instead of copying the whole subject each time.
    // Cost: O(1) when `subject` is cached; otherwise O(n), n = chars of
    // `subject`, to collect its chars once.
    pub fn of_subject(subject: &Arc<crate::value::StrBody>) -> Self {
        if subject.len() < SUBJECT_CACHE_MIN_BYTES {
            return Self::of_short_subject(Arc::clone(subject));
        }
        if let Some(hit) = Self::cached(subject.as_str()) {
            return hit;
        }
        let stripped = Arc::new(std::sync::OnceLock::new());
        let target = Self::build_with(
            Arc::clone(subject),
            StrippedSlot::Shared(Arc::clone(&stripped)),
        );
        SUBJECT_CACHE.with(|cache| {
            let mut cache = cache.borrow_mut();
            cache.retain(|entry| entry.subject.strong_count() > 0);
            if cache.len() >= SUBJECT_CACHE_SLOTS {
                cache.pop();
            }
            cache.insert(
                0,
                CachedSubject {
                    subject: Arc::downgrade(subject),
                    ptr: subject.as_ptr(),
                    len: subject.len(),
                    chars: Arc::clone(&target.chars),
                    ascii: target.ascii,
                    stripped,
                },
            );
        });
        target
    }

    /// The string a regex entry point matches `subject` against, primed in
    /// the subject cache so the engine's [`MatchTarget::new`] on it shares one
    /// target. A `Str` hands back its own payload (a refcount bump), which is
    /// what lets repeated matches on one string find the same entry.
    // Cost: O(1) for a cached `Str` or a subject too short to cache;
    // otherwise O(n), n = chars of the subject's string form, to build it once.
    pub fn primed_subject(subject: &crate::value::Value) -> Arc<crate::value::StrBody> {
        let arc = match subject.view() {
            crate::value::ValueView::Str(arc) => Arc::clone(&arc),
            _ => Arc::new(subject.to_string_value().into()),
        };
        // Priming only pays off for a subject the cache will keep. A shorter
        // one is not cached, so `of_subject` would build a target only to
        // drop it, and the engine's `MatchTarget::new` builds its own anyway:
        // that was a second full build (chars, three `Arc`s) on every `~~`
        // against a short line.
        if arc.len() >= SUBJECT_CACHE_MIN_BYTES {
            Self::of_subject(&arc);
        }
        arc
    }

    fn cached(text: &str) -> Option<Self> {
        if text.len() < SUBJECT_CACHE_MIN_BYTES {
            return None;
        }
        SUBJECT_CACHE.with(|cache| {
            let cache = cache.borrow();
            cache.iter().find_map(|entry| {
                if entry.ptr != text.as_ptr() || entry.len != text.len() {
                    return None;
                }
                let live = entry.subject.upgrade()?;
                if live.as_ptr() != text.as_ptr() || live.len() != text.len() {
                    return None;
                }
                // The text, chars and mark-stripped view are shared; the
                // grammar cursor class is per engine run, so a parse stamping
                // its class cannot relabel a later plain match of this string.
                Some(Self {
                    text: live,
                    chars: Arc::clone(&entry.chars),
                    ascii: entry.ascii,
                    run: RunState::new(StrippedSlot::Shared(Arc::clone(&entry.stripped))),
                })
            })
        })
    }

    /// The target for a `Str` payload, sharing the chars built for it when it
    /// is the same payload as the previous call's. A line matched against
    /// several patterns in a row (`$l ~~ /a/; $l ~~ /b/`), or one constant
    /// matched in a loop, collects its chars once instead of once per match.
    ///
    /// A hit is an identity test, as in [`Self::cached`]: the memo holds the
    /// previous payload's `Weak`, which keeps that allocation from being freed
    /// and reused, so an equal address is the same payload. A `Str` payload
    /// is never mutated behind a live `Weak` (`str_appended_nfc` needs
    /// `Arc::get_mut`, which refuses), so its chars are still the ones built.
    /// Only the chars are shared: the run state (cursor class, mark-stripped
    /// view) is the target's own, as for any other build.
    // Cost: O(1) on a hit; otherwise O(n), n = chars of `subject`, to build.
    fn of_short_subject(subject: Arc<crate::value::StrBody>) -> Self {
        let hit = LAST_SHORT.with(|last| {
            last.borrow()
                .as_ref()
                .filter(|last| std::ptr::eq(last.subject.as_ptr(), Arc::as_ptr(&subject)))
                .map(|last| (Arc::clone(&last.chars), last.ascii))
        });
        if let Some((chars, ascii)) = hit {
            return Self {
                text: subject,
                chars,
                ascii,
                run: RunState::new(StrippedSlot::Own(std::sync::OnceLock::new())),
            };
        }
        let target = Self::build(subject);
        LAST_SHORT.with(|last| {
            *last.borrow_mut() = Some(LastShort {
                subject: Arc::downgrade(&target.text),
                chars: Arc::clone(&target.chars),
                ascii: target.ascii,
            });
        });
        target
    }

    fn build(text: Arc<crate::value::StrBody>) -> Self {
        Self::build_with(text, StrippedSlot::Own(std::sync::OnceLock::new()))
    }

    fn build_with(text: Arc<crate::value::StrBody>, stripped: StrippedSlot) -> Self {
        super::stats::record_regex_match_target_built();
        let ascii = text.is_ascii();
        Self {
            chars: collect_chars(&text, ascii),
            ascii,
            text,
            run: RunState::new(stripped),
        }
    }

    /// A target for a derived match space — the mark-stripped (`:m`) or
    /// case-folded (`:i`) subject the engine actually matched against. The
    /// chars ARE the space the engine's spans index into; the text form is
    /// synthesized from them.
    pub fn from_chars(chars: &[char]) -> Self {
        let text: String = chars.iter().collect();
        let ascii = text.is_ascii();
        Self {
            text: Arc::new(text.into()),
            chars: chars.into(),
            ascii,
            run: RunState::new(StrippedSlot::Own(std::sync::OnceLock::new())),
        }
    }

    /// The mark-stripped view when a `:m` use already built it, else `None`.
    // Cost: O(1).
    pub fn stripped_if_built(&self) -> Option<&StrippedMatchTarget> {
        self.run.stripped.cell().get()
    }

    /// Return the subject with combining marks removed, building it only on
    /// the first `:ignoremark` use for this match target.
    pub fn stripped(&self) -> &StrippedMatchTarget {
        self.run.stripped.cell().get_or_init(|| {
            let (chars, stripped_to_original) = super::marks::strip_marks_text(&self.chars);
            let stripped_len = chars.len();
            let mut original_to_stripped = Vec::with_capacity(self.chars.len() + 1);
            let mut stripped_pos = 0usize;
            for original_pos in 0..=self.chars.len() {
                while stripped_pos < stripped_to_original.len()
                    && stripped_to_original[stripped_pos] < original_pos
                {
                    stripped_pos += 1;
                }
                original_to_stripped.push(stripped_pos.min(stripped_len));
            }
            StrippedMatchTarget {
                unchanged: chars == *self.chars,
                chars: chars.into(),
                stripped_to_original: stripped_to_original.into(),
                original_to_stripped: original_to_stripped.into(),
            }
        })
    }

    /// The grammar class cursors of this parse report, or `None` for a plain
    /// regex match (a bare `Match`).
    pub fn cursor_class(&self) -> Option<Symbol> {
        match self.run.cursor_class.load(Ordering::Relaxed) {
            0 => None,
            biased => Some(Symbol::from_raw(biased - 1)),
        }
    }

    /// Stamp the grammar class on this parse run. Shared with every target
    /// already cloned from this one, so the whole cursor tree retags at once.
    /// A target that already carries a class keeps it: a grammar whose token
    /// delegates to another grammar must not have its inner cursors relabelled
    /// by the outer parse (and vice versa — first stamp wins, which is the
    /// innermost completed parse).
    pub fn set_cursor_class(&self, class: Symbol) {
        let _ = self.run.cursor_class.compare_exchange(
            0,
            class.raw() + 1,
            Ordering::Relaxed,
            Ordering::Relaxed,
        );
    }

    /// Whether `other` is this same engine run's target (a clone of it): the
    /// same subject buffer and the same cursor-class cell, so a `Match` built
    /// against one answers exactly as one built against the other.
    // Cost: O(1).
    pub fn same_run(&self, other: &MatchTarget) -> bool {
        Arc::ptr_eq(&self.chars, &other.chars) && Arc::ptr_eq(&self.run, &other.run)
    }

    /// What `.orig` answers: the value parsed, else the subject's text.
    // Cost: O(1).
    pub fn orig(&self) -> crate::value::Value {
        match self.run.orig.get() {
            Some(orig) => orig.clone(),
            None => crate::value::Value::str_arc(Arc::clone(&self.text)),
        }
    }

    /// The whole subject as a string.
    pub fn text(&self) -> &Arc<crate::value::StrBody> {
        &self.text
    }

    /// The subject as absolute char positions.
    pub fn chars(&self) -> &[char] {
        &self.chars
    }

    /// The subject's text when it is all ASCII, so a byte index is a char
    /// index and a byte search answers a char search.
    // Cost: O(1).
    pub fn ascii_text(&self) -> Option<&Arc<crate::value::StrBody>> {
        self.ascii.then_some(&self.text)
    }

    /// The text of a recorded span as a `Str` value, clamped to the subject
    /// bounds. On an ASCII subject (char index == byte index) it shares the
    /// subject's buffer ([`crate::value::StrBody::slice_of`]); otherwise the
    /// span is re-encoded as by [`Self::span_str`].
    // Cost: O(1) when shared; O(m) otherwise, m = chars of the span.
    pub fn span_value(&self, from: usize, to: usize) -> crate::value::Value {
        if self.ascii {
            let len = self.chars.len();
            let a = from.min(len);
            let b = to.clamp(a, len);
            return crate::value::Value::str_from_body(crate::value::StrBody::slice_of(
                &self.text, a, b,
            ));
        }
        crate::value::Value::str(self.span_str(from, to))
    }

    /// The text of a recorded span, clamped to the subject bounds.
    pub fn span_str(&self, from: usize, to: usize) -> String {
        let len = self.chars.len();
        let a = from.min(len);
        let b = to.clamp(a, len);
        if self.ascii {
            return self.text[a..b].to_string();
        }
        self.chars[a..b].iter().collect()
    }
}

/// `text`'s chars in one exactly-sized allocation.
///
/// `text.chars().collect::<Arc<[char]>>()` costs several: `Chars` reports a
/// lower size bound of a quarter of the byte length, so the intermediate `Vec`
/// regrows, and the `Arc` is then a fresh allocation the `Vec` is copied into.
/// On a short subject that was four of the six allocations of every
/// [`MatchTarget::build`], i.e. of every match attempt.
// Cost: O(n), n = bytes of `text` (one extra counting pass, and a second
// allocation, when not ASCII).
fn collect_chars(text: &str, ascii: bool) -> Arc<[char]> {
    if ascii {
        // `Map<Bytes>` is `TrustedLen`, so this collects straight into one
        // allocation of the right size.
        return text.bytes().map(char::from).collect();
    }
    // Sized exactly: no regrowth, just the one copy into the `Arc`.
    let mut chars = Vec::with_capacity(text.chars().count());
    chars.extend(text.chars());
    chars.into()
}

impl std::fmt::Debug for MatchTarget {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("MatchTarget")
            .field("len", &self.chars.len())
            .finish()
    }
}
