//! Bracketed source comments shared by the main and regex code scanners.

/// Both coordinate systems used by source scanners, computed in one pass.
#[derive(Debug, PartialEq, Eq)]
pub(crate) struct CommentSpan {
    pub chars: usize,
    pub bytes: usize,
}

/// Scan an embedded or declarator comment, including repeated delimiters and
/// nesting. Quotes and other bracket kinds inside the comment are plain data.
/// Each input character is consumed once; no suffix strings are allocated.
// Cost: O(n), n = comment length; O(1) auxiliary space.
pub(crate) fn bracketed_comment_len(input: impl Iterator<Item = char>) -> Option<CommentSpan> {
    let mut input = input.peekable();
    if input.next()? != '#' || !matches!(input.next()?, '\x60' | '|' | '=') {
        return None;
    }
    let open = input.next()?;
    let close = matching_bracket(open)?;
    let mut width = 1usize;
    let mut span = CommentSpan {
        chars: 3,
        bytes: 2 + open.len_utf8(),
    };
    while input.peek() == Some(&open) {
        input.next();
        width += 1;
        span.chars += 1;
        span.bytes += open.len_utf8();
    }
    let mut depth = 1usize;
    let mut previous = None;
    let mut run = 0usize;
    for ch in input {
        span.chars += 1;
        span.bytes += ch.len_utf8();
        if ch != open && ch != close {
            previous = None;
            run = 0;
            continue;
        }
        run = if previous == Some(ch) { run + 1 } else { 1 };
        previous = Some(ch);
        if run == width {
            run = 0;
            if ch == open {
                depth += 1;
            } else {
                depth -= 1;
                if depth == 0 {
                    return Some(span);
                }
            }
        }
    }
    None
}

/// The length of the whitespace and comments `text` starts with: plain `#`
/// line comments, embedded ``#`(...)`` comments and `#|` / `#=` declarator
/// comments. `None` when the run holds what Rakudo keeps as a node of its own
/// (Pod) or an unterminated comment, so a caller placing statements around it
/// can tell it cannot.
// Cost: O(n), n = length of the run.
pub(crate) fn trivia_len(text: &str) -> Option<usize> {
    let mut at = 0;
    let mut line_start = false;
    loop {
        let rest = &text[at..];
        let blank = rest.len() - rest.trim_start().len();
        if blank > 0 {
            line_start = rest[..blank].contains('\n');
            at += blank;
            continue;
        }
        // A `#|` / `#=` declarator comment is documentation of a declaration
        // (`WHY`), not a node among the statements: rakudo 2026.11 places the
        // statements around it as around any comment. Its bracketed form
        // (`#|(...)`) is read like an embedded comment.
        if (rest.starts_with("#|") || rest.starts_with("#="))
            && let Some(span) = bracketed_comment_len(rest.chars())
        {
            at += span.bytes;
            line_start = false;
            continue;
        }
        if rest.starts_with("#\x60") {
            at += bracketed_comment_len(rest.chars())?.bytes;
            line_start = false;
            continue;
        }
        if rest.starts_with('#') {
            at += rest.find('\n').unwrap_or(rest.len());
            continue;
        }
        if line_start && rest.starts_with('=') {
            return None;
        }
        return Some(at);
    }
}

/// Where the `;` terminators after a statement end: `text` starts right after
/// the statement, and the answer is the offset just past its last `;`
/// (whitespace and comments before each one included), `0` when none
/// follows. `None` when [`trivia_len`] cannot read the text between them.
// Cost: O(n), n = length of the terminators and the trivia around them.
pub(crate) fn terminators_end(text: &str) -> Option<usize> {
    let (mut at, mut end) = (0, 0);
    loop {
        at += trivia_len(&text[at..])?;
        if !text[at..].starts_with(';') {
            return Some(end);
        }
        at += 1;
        end = at;
    }
}

/// Where a list of statements written in `text` ends, as a RakuAST
/// `StatementList`'s range does: its first statement starts at `first`, its
/// last ends at `last`, and the list runs on over the `;` terminators after
/// it. `None` unless everything else in `text` is whitespace and comments
/// ([`trivia_len`]): text no statement accounts for means a statement is
/// missing, and Pod is a node of its own.
// Cost: O(n), n = length of the text around the statements.
pub(crate) fn statement_list_end(text: &str, first: usize, last: usize) -> Option<usize> {
    let leading = text.get(..first)?;
    if trivia_len(leading)? != leading.len() {
        return None;
    }
    let tail = text.get(last..)?;
    let end = terminators_end(tail)?;
    (trivia_len(&tail[end..])? == tail.len() - end).then_some(last + end)
}

/// The closing bracket of an opening one: the bracket pairs rakudo accepts
/// as quote, comment and adverb delimiters (`$brackets` in NQP's
/// `HLL::Grammar`), in its order. This is the one table every delimiter
/// consumer reads (`#\`≪ ... ≫`, `q≤ ... ≥`).
///
/// rakudo normalizes its source to NFC, so `U+2329 〈` arrives as `U+3008`;
/// mutsu reads source unnormalized and lists both spellings.
// Cost: O(1).
pub(crate) fn matching_bracket(c: char) -> Option<char> {
    match c {
        '\u{0028}' => Some('\u{0029}'), // ( )
        '\u{003C}' => Some('\u{003E}'), // < >
        '\u{005B}' => Some('\u{005D}'), // [ ]
        '\u{007B}' => Some('\u{007D}'), // { }
        '\u{00AB}' => Some('\u{00BB}'), // « »
        '\u{0F3A}' => Some('\u{0F3B}'), // ༺ ༻
        '\u{0F3C}' => Some('\u{0F3D}'), // ༼ ༽
        '\u{169B}' => Some('\u{169C}'), // ᚛ ᚜
        '\u{2018}' => Some('\u{2019}'), // ‘ ’
        '\u{201A}' => Some('\u{2019}'), // ‚ ’
        '\u{201B}' => Some('\u{2019}'), // ‛ ’
        '\u{201C}' => Some('\u{201D}'), // “ ”
        '\u{201E}' => Some('\u{201D}'), // „ ”
        '\u{201F}' => Some('\u{201D}'), // ‟ ”
        '\u{2039}' => Some('\u{203A}'), // ‹ ›
        '\u{2045}' => Some('\u{2046}'), // ⁅ ⁆
        '\u{207D}' => Some('\u{207E}'), // ⁽ ⁾
        '\u{208D}' => Some('\u{208E}'), // ₍ ₎
        '\u{2208}' => Some('\u{220B}'), // ∈ ∋
        '\u{2209}' => Some('\u{220C}'), // ∉ ∌
        '\u{220A}' => Some('\u{220D}'), // ∊ ∍
        '\u{2215}' => Some('\u{29F5}'), // ∕ ⧵
        '\u{223C}' => Some('\u{223D}'), // ∼ ∽
        '\u{2243}' => Some('\u{22CD}'), // ≃ ⋍
        '\u{2252}' => Some('\u{2253}'), // ≒ ≓
        '\u{2254}' => Some('\u{2255}'), // ≔ ≕
        '\u{2264}' => Some('\u{2265}'), // ≤ ≥
        '\u{2266}' => Some('\u{2267}'), // ≦ ≧
        '\u{2268}' => Some('\u{2269}'), // ≨ ≩
        '\u{226A}' => Some('\u{226B}'), // ≪ ≫
        '\u{226E}' => Some('\u{226F}'), // ≮ ≯
        '\u{2270}' => Some('\u{2271}'), // ≰ ≱
        '\u{2272}' => Some('\u{2273}'), // ≲ ≳
        '\u{2274}' => Some('\u{2275}'), // ≴ ≵
        '\u{2276}' => Some('\u{2277}'), // ≶ ≷
        '\u{2278}' => Some('\u{2279}'), // ≸ ≹
        '\u{227A}' => Some('\u{227B}'), // ≺ ≻
        '\u{227C}' => Some('\u{227D}'), // ≼ ≽
        '\u{227E}' => Some('\u{227F}'), // ≾ ≿
        '\u{2280}' => Some('\u{2281}'), // ⊀ ⊁
        '\u{2282}' => Some('\u{2283}'), // ⊂ ⊃
        '\u{2284}' => Some('\u{2285}'), // ⊄ ⊅
        '\u{2286}' => Some('\u{2287}'), // ⊆ ⊇
        '\u{2288}' => Some('\u{2289}'), // ⊈ ⊉
        '\u{228A}' => Some('\u{228B}'), // ⊊ ⊋
        '\u{228F}' => Some('\u{2290}'), // ⊏ ⊐
        '\u{2291}' => Some('\u{2292}'), // ⊑ ⊒
        '\u{2298}' => Some('\u{29B8}'), // ⊘ ⦸
        '\u{22A2}' => Some('\u{22A3}'), // ⊢ ⊣
        '\u{22A6}' => Some('\u{2ADE}'), // ⊦ ⫞
        '\u{22A8}' => Some('\u{2AE4}'), // ⊨ ⫤
        '\u{22A9}' => Some('\u{2AE3}'), // ⊩ ⫣
        '\u{22AB}' => Some('\u{2AE5}'), // ⊫ ⫥
        '\u{22B0}' => Some('\u{22B1}'), // ⊰ ⊱
        '\u{22B2}' => Some('\u{22B3}'), // ⊲ ⊳
        '\u{22B4}' => Some('\u{22B5}'), // ⊴ ⊵
        '\u{22B6}' => Some('\u{22B7}'), // ⊶ ⊷
        '\u{22C9}' => Some('\u{22CA}'), // ⋉ ⋊
        '\u{22CB}' => Some('\u{22CC}'), // ⋋ ⋌
        '\u{22D0}' => Some('\u{22D1}'), // ⋐ ⋑
        '\u{22D6}' => Some('\u{22D7}'), // ⋖ ⋗
        '\u{22D8}' => Some('\u{22D9}'), // ⋘ ⋙
        '\u{22DA}' => Some('\u{22DB}'), // ⋚ ⋛
        '\u{22DC}' => Some('\u{22DD}'), // ⋜ ⋝
        '\u{22DE}' => Some('\u{22DF}'), // ⋞ ⋟
        '\u{22E0}' => Some('\u{22E1}'), // ⋠ ⋡
        '\u{22E2}' => Some('\u{22E3}'), // ⋢ ⋣
        '\u{22E4}' => Some('\u{22E5}'), // ⋤ ⋥
        '\u{22E6}' => Some('\u{22E7}'), // ⋦ ⋧
        '\u{22E8}' => Some('\u{22E9}'), // ⋨ ⋩
        '\u{22EA}' => Some('\u{22EB}'), // ⋪ ⋫
        '\u{22EC}' => Some('\u{22ED}'), // ⋬ ⋭
        '\u{22F0}' => Some('\u{22F1}'), // ⋰ ⋱
        '\u{22F2}' => Some('\u{22FA}'), // ⋲ ⋺
        '\u{22F3}' => Some('\u{22FB}'), // ⋳ ⋻
        '\u{22F4}' => Some('\u{22FC}'), // ⋴ ⋼
        '\u{22F6}' => Some('\u{22FD}'), // ⋶ ⋽
        '\u{22F7}' => Some('\u{22FE}'), // ⋷ ⋾
        '\u{2308}' => Some('\u{2309}'), // ⌈ ⌉
        '\u{230A}' => Some('\u{230B}'), // ⌊ ⌋
        '\u{2329}' => Some('\u{232A}'), // 〈 〉 (NFC: U+3008)
        '\u{23B4}' => Some('\u{23B5}'), // ⎴ ⎵
        '\u{2768}' => Some('\u{2769}'), // ❨ ❩
        '\u{276A}' => Some('\u{276B}'), // ❪ ❫
        '\u{276C}' => Some('\u{276D}'), // ❬ ❭
        '\u{276E}' => Some('\u{276F}'), // ❮ ❯
        '\u{2770}' => Some('\u{2771}'), // ❰ ❱
        '\u{2772}' => Some('\u{2773}'), // ❲ ❳
        '\u{2774}' => Some('\u{2775}'), // ❴ ❵
        '\u{27C3}' => Some('\u{27C4}'), // ⟃ ⟄
        '\u{27C5}' => Some('\u{27C6}'), // ⟅ ⟆
        '\u{27D5}' => Some('\u{27D6}'), // ⟕ ⟖
        '\u{27DD}' => Some('\u{27DE}'), // ⟝ ⟞
        '\u{27E2}' => Some('\u{27E3}'), // ⟢ ⟣
        '\u{27E4}' => Some('\u{27E5}'), // ⟤ ⟥
        '\u{27E6}' => Some('\u{27E7}'), // ⟦ ⟧
        '\u{27E8}' => Some('\u{27E9}'), // ⟨ ⟩
        '\u{27EA}' => Some('\u{27EB}'), // ⟪ ⟫
        '\u{2983}' => Some('\u{2984}'), // ⦃ ⦄
        '\u{2985}' => Some('\u{2986}'), // ⦅ ⦆
        '\u{2987}' => Some('\u{2988}'), // ⦇ ⦈
        '\u{2989}' => Some('\u{298A}'), // ⦉ ⦊
        '\u{298B}' => Some('\u{298C}'), // ⦋ ⦌
        '\u{298D}' => Some('\u{2990}'), // ⦍ ⦐
        '\u{298F}' => Some('\u{298E}'), // ⦏ ⦎
        '\u{2991}' => Some('\u{2992}'), // ⦑ ⦒
        '\u{2993}' => Some('\u{2994}'), // ⦓ ⦔
        '\u{2995}' => Some('\u{2996}'), // ⦕ ⦖
        '\u{2997}' => Some('\u{2998}'), // ⦗ ⦘
        '\u{29C0}' => Some('\u{29C1}'), // ⧀ ⧁
        '\u{29C4}' => Some('\u{29C5}'), // ⧄ ⧅
        '\u{29CF}' => Some('\u{29D0}'), // ⧏ ⧐
        '\u{29D1}' => Some('\u{29D2}'), // ⧑ ⧒
        '\u{29D4}' => Some('\u{29D5}'), // ⧔ ⧕
        '\u{29D8}' => Some('\u{29D9}'), // ⧘ ⧙
        '\u{29DA}' => Some('\u{29DB}'), // ⧚ ⧛
        '\u{29F8}' => Some('\u{29F9}'), // ⧸ ⧹
        '\u{29FC}' => Some('\u{29FD}'), // ⧼ ⧽
        '\u{2A2B}' => Some('\u{2A2C}'), // ⨫ ⨬
        '\u{2A2D}' => Some('\u{2A2E}'), // ⨭ ⨮
        '\u{2A34}' => Some('\u{2A35}'), // ⨴ ⨵
        '\u{2A3C}' => Some('\u{2A3D}'), // ⨼ ⨽
        '\u{2A64}' => Some('\u{2A65}'), // ⩤ ⩥
        '\u{2A79}' => Some('\u{2A7A}'), // ⩹ ⩺
        '\u{2A7D}' => Some('\u{2A7E}'), // ⩽ ⩾
        '\u{2A7F}' => Some('\u{2A80}'), // ⩿ ⪀
        '\u{2A81}' => Some('\u{2A82}'), // ⪁ ⪂
        '\u{2A83}' => Some('\u{2A84}'), // ⪃ ⪄
        '\u{2A8B}' => Some('\u{2A8C}'), // ⪋ ⪌
        '\u{2A91}' => Some('\u{2A92}'), // ⪑ ⪒
        '\u{2A93}' => Some('\u{2A94}'), // ⪓ ⪔
        '\u{2A95}' => Some('\u{2A96}'), // ⪕ ⪖
        '\u{2A97}' => Some('\u{2A98}'), // ⪗ ⪘
        '\u{2A99}' => Some('\u{2A9A}'), // ⪙ ⪚
        '\u{2A9B}' => Some('\u{2A9C}'), // ⪛ ⪜
        '\u{2AA1}' => Some('\u{2AA2}'), // ⪡ ⪢
        '\u{2AA6}' => Some('\u{2AA7}'), // ⪦ ⪧
        '\u{2AA8}' => Some('\u{2AA9}'), // ⪨ ⪩
        '\u{2AAA}' => Some('\u{2AAB}'), // ⪪ ⪫
        '\u{2AAC}' => Some('\u{2AAD}'), // ⪬ ⪭
        '\u{2AAF}' => Some('\u{2AB0}'), // ⪯ ⪰
        '\u{2AB3}' => Some('\u{2AB4}'), // ⪳ ⪴
        '\u{2ABB}' => Some('\u{2ABC}'), // ⪻ ⪼
        '\u{2ABD}' => Some('\u{2ABE}'), // ⪽ ⪾
        '\u{2ABF}' => Some('\u{2AC0}'), // ⪿ ⫀
        '\u{2AC1}' => Some('\u{2AC2}'), // ⫁ ⫂
        '\u{2AC3}' => Some('\u{2AC4}'), // ⫃ ⫄
        '\u{2AC5}' => Some('\u{2AC6}'), // ⫅ ⫆
        '\u{2ACD}' => Some('\u{2ACE}'), // ⫍ ⫎
        '\u{2ACF}' => Some('\u{2AD0}'), // ⫏ ⫐
        '\u{2AD1}' => Some('\u{2AD2}'), // ⫑ ⫒
        '\u{2AD3}' => Some('\u{2AD4}'), // ⫓ ⫔
        '\u{2AD5}' => Some('\u{2AD6}'), // ⫕ ⫖
        '\u{2AEC}' => Some('\u{2AED}'), // ⫬ ⫭
        '\u{2AF7}' => Some('\u{2AF8}'), // ⫷ ⫸
        '\u{2AF9}' => Some('\u{2AFA}'), // ⫹ ⫺
        '\u{2E02}' => Some('\u{2E03}'), // ⸂ ⸃
        '\u{2E04}' => Some('\u{2E05}'), // ⸄ ⸅
        '\u{2E09}' => Some('\u{2E0A}'), // ⸉ ⸊
        '\u{2E0C}' => Some('\u{2E0D}'), // ⸌ ⸍
        '\u{2E1C}' => Some('\u{2E1D}'), // ⸜ ⸝
        '\u{2E20}' => Some('\u{2E21}'), // ⸠ ⸡
        '\u{2E28}' => Some('\u{2E29}'), // ⸨ ⸩
        '\u{3008}' => Some('\u{3009}'), // 〈 〉
        '\u{300A}' => Some('\u{300B}'), // 《 》
        '\u{300C}' => Some('\u{300D}'), // 「 」
        '\u{300E}' => Some('\u{300F}'), // 『 』
        '\u{3010}' => Some('\u{3011}'), // 【 】
        '\u{3014}' => Some('\u{3015}'), // 〔 〕
        '\u{3016}' => Some('\u{3017}'), // 〖 〗
        '\u{3018}' => Some('\u{3019}'), // 〘 〙
        '\u{301A}' => Some('\u{301B}'), // 〚 〛
        '\u{301D}' => Some('\u{301E}'), // 〝 〞
        '\u{FE17}' => Some('\u{FE18}'), // ︗ ︘
        '\u{FE35}' => Some('\u{FE36}'), // ︵ ︶
        '\u{FE37}' => Some('\u{FE38}'), // ︷ ︸
        '\u{FE39}' => Some('\u{FE3A}'), // ︹ ︺
        '\u{FE3B}' => Some('\u{FE3C}'), // ︻ ︼
        '\u{FE3D}' => Some('\u{FE3E}'), // ︽ ︾
        '\u{FE3F}' => Some('\u{FE40}'), // ︿ ﹀
        '\u{FE41}' => Some('\u{FE42}'), // ﹁ ﹂
        '\u{FE43}' => Some('\u{FE44}'), // ﹃ ﹄
        '\u{FE47}' => Some('\u{FE48}'), // ﹇ ﹈
        '\u{FE59}' => Some('\u{FE5A}'), // ﹙ ﹚
        '\u{FE5B}' => Some('\u{FE5C}'), // ﹛ ﹜
        '\u{FE5D}' => Some('\u{FE5E}'), // ﹝ ﹞
        '\u{FF08}' => Some('\u{FF09}'), // （ ）
        '\u{FF1C}' => Some('\u{FF1E}'), // ＜ ＞
        '\u{FF3B}' => Some('\u{FF3D}'), // ［ ］
        '\u{FF5B}' => Some('\u{FF5D}'), // ｛ ｝
        '\u{FF5F}' => Some('\u{FF60}'), // ｟ ｠
        '\u{FF62}' => Some('\u{FF63}'), // ｢ ｣
        '\u{27EE}' => Some('\u{27EF}'), // ⟮ ⟯
        '\u{2E24}' => Some('\u{2E25}'), // ⸤ ⸥
        '\u{27EC}' => Some('\u{27ED}'), // ⟬ ⟭
        '\u{2E22}' => Some('\u{2E23}'), // ⸢ ⸣
        '\u{2E26}' => Some('\u{2E27}'), // ⸦ ⸧
        _ => None,
    }
}

/// Skip a bracketed comment — ``#`{ ... }`` or a declarator block `#|{ ... }`
/// / `#={ ... }` — returning the input after it, or `None` when `input` does
/// not start with one that closes. Rakudo's regex whitespace is the main
/// language's `ws`, so the regex scanners skip comments with this too.
// Cost: O(n), n = length of the comment.
pub(crate) fn skip_bracketed_comment(input: &str) -> Option<&str> {
    if !(input.starts_with("#`") || input.starts_with("#|") || input.starts_with("#=")) {
        return None;
    }
    let span = bracketed_comment_len(input.chars())?;
    input.get(span.bytes..)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn trivia_and_terminators() {
        assert_eq!(trivia_len("  # c\n  #\x60(x) 1"), Some(14));
        assert_eq!(trivia_len("\n=begin pod\n"), None);
        // Declarator comments are trivia, line and bracketed forms alike.
        assert_eq!(trivia_len(" #| doc\n"), Some(8));
        assert_eq!(trivia_len("#|( a\n b ) 1"), Some(11));
        assert_eq!(terminators_end(" ;; # c\n ; }"), Some(10));
        assert_eq!(terminators_end(" # c\n }"), Some(0));
        assert_eq!(terminators_end("; #= d\n;"), Some(8));
        assert_eq!(statement_list_end(" # c\n 1 ; # d\n", 6, 7), Some(9));
        assert_eq!(statement_list_end(" 1; x", 1, 2), None);
    }

    fn remainder(source: &str) -> Option<&str> {
        let span = bracketed_comment_len(source.chars())?;
        // A char-based regex cursor and a UTF-8 parser must stop together.
        assert_eq!(
            source.chars().skip(span.chars).collect::<String>(),
            source[span.bytes..]
        );
        Some(&source[span.bytes..])
    }

    #[test]
    fn comment_contents_are_not_code() {
        assert_eq!(remainder("#\x60( } don't \" )tail"), Some("tail"));
        assert_eq!(remainder("#|[ unmatched } and ' ]tail"), Some("tail"));
        assert_eq!(remainder("#={ }tail"), Some("tail"));
    }

    #[test]
    fn repeated_delimiters_and_nesting() {
        assert_eq!(
            remainder("#\x60{ outer { inner } after }tail"),
            Some("tail")
        );
        assert_eq!(
            remainder("#\x60{{ outer {{ inner }} after }}tail"),
            Some("tail")
        );
        assert_eq!(
            remainder("#|[[ outer [[ inner ]] after ]]tail"),
            Some("tail")
        );
    }

    #[test]
    fn unicode_offsets_agree() {
        assert_eq!(
            remainder(
                "#\x60\u{ab}\u{ab} outer \u{ab}\u{ab} inner \u{bb}\u{bb} after \u{bb}\u{bb}tail"
            ),
            Some("tail")
        );
    }

    #[test]
    fn an_incomplete_close_run_is_comment_text() {
        let source = format!(
            "#\x60{}x{}x{}tail",
            "(".repeat(1024),
            ")".repeat(1023),
            ")".repeat(1024)
        );
        assert_eq!(remainder(&source), Some("tail"));
    }

    #[test]
    fn malformed_comments_do_not_produce_a_span() {
        for source in [
            "#\x60",
            "#\x60x",
            "#\x60(missing",
            "#|{missing",
            "#=missing",
            " #\x60(ok)",
        ] {
            assert!(remainder(source).is_none(), "{source}");
        }
    }
}
