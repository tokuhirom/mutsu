//! The error a parse reports (ADR-21905 D4).
//!
//! The parser and the RakuAST frontend fail with a [`ParseFailure`]: the
//! message, where it happened, and the `X::*` exception it raises as a
//! [`CompileError`]. The interpreter turns it into its own runtime error where
//! a parse is run (`impl From<ParseFailure> for RuntimeError`).
//!
//! Parse-time code (a `BEGIN` block, a module loaded by `use`) can fail with a
//! runtime error of the interpreter's own. Such an error crosses the parse
//! untouched: `ParseFailure::host` carries it, opaquely, and the interpreter
//! gets the very same error back.

use super::compile_error::CompileError;
use std::any::Any;
use std::borrow::Cow;

/// What kind of parse failure an error is, for the CLI's rendering.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum RuntimeErrorCode {
    ParseUnparsed,
    ParseExpected,
    ParseGeneric,
}

impl std::fmt::Display for RuntimeErrorCode {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let name = match self {
            RuntimeErrorCode::ParseUnparsed => "PARSE_UNPARSED",
            RuntimeErrorCode::ParseExpected => "PARSE_EXPECTED",
            RuntimeErrorCode::ParseGeneric => "PARSE_GENERIC",
        };
        write!(f, "{}", name)
    }
}

impl RuntimeErrorCode {
    pub fn is_parse(self) -> bool {
        matches!(
            self,
            RuntimeErrorCode::ParseUnparsed
                | RuntimeErrorCode::ParseExpected
                | RuntimeErrorCode::ParseGeneric
        )
    }
}

/// A failed parse. See the module documentation.
#[derive(Debug, Default)]
pub struct ParseFailure {
    pub message: Cow<'static, str>,
    /// The `X::*` exception the failure raises.
    pub exception: Option<Box<CompileError>>,
    /// Where and how it failed; boxed so a `Result` carrying the failure
    /// stays small.
    pub detail: Option<Box<ParseDetail>>,
}

/// The cold part of a [`ParseFailure`].
#[derive(Debug, Default)]
pub struct ParseDetail {
    pub code: Option<RuntimeErrorCode>,
    pub line: Option<usize>,
    pub column: Option<usize>,
    /// The position the `------>` snippet points at, when it differs from
    /// `line`/`column` (#8329).
    pub echo: Option<(usize, usize)>,
    pub hint: Option<String>,
    /// Source text before and after the failure on its line (`X::Comp.pre`
    /// and `.post`).
    pub pre_post: Option<(String, String)>,
    /// Character offset of the failure in the parsed source (`X::Comp.pos`).
    pub parse_pos: Option<usize>,
    /// The file that failed to parse and its source, for a failure inside a
    /// `use`d module rather than the entry point.
    pub source_file_text: Option<(String, String)>,
    /// The other errors of the same compile, in the order they are reported.
    pub grouped: Vec<ParseFailure>,
    /// The worries reported next to the errors, as the report lists them.
    pub other_worries: Vec<String>,
    /// The interpreter's own error, when parse-time code raised it. See the
    /// module documentation.
    pub host: Option<Box<dyn Any + Send>>,
}

impl ParseFailure {
    /// A failure with `message`.
    // Cost: O(1).
    pub fn new(message: impl Into<Cow<'static, str>>) -> Self {
        ParseFailure {
            message: message.into(),
            ..Default::default()
        }
    }

    /// A failure that is the typed exception `exception` (an `X::*`).
    // Cost: O(n), n = attributes of the exception.
    pub fn typed(exception: super::compile_error::CompileError) -> Self {
        ParseFailure {
            message: exception.message().into(),
            exception: Some(Box::new(exception)),
            ..Default::default()
        }
    }

    /// A failure with `message` of kind `code` at `line`/`column`.
    // Cost: O(1).
    pub fn with_location(
        message: impl Into<Cow<'static, str>>,
        code: RuntimeErrorCode,
        line: usize,
        column: usize,
    ) -> Self {
        ParseFailure {
            message: message.into(),
            exception: None,
            detail: Some(Box::new(ParseDetail {
                code: Some(code),
                line: Some(line),
                column: Some(column),
                ..Default::default()
            })),
        }
    }

    /// The detail, allocated on first write.
    pub fn detail_mut(&mut self) -> &mut ParseDetail {
        self.detail.get_or_insert_with(Default::default)
    }
    fn detail(&self) -> Option<&ParseDetail> {
        self.detail.as_deref()
    }

    pub fn set_code(&mut self, v: Option<RuntimeErrorCode>) {
        self.detail_mut().code = v;
    }
    pub fn set_line(&mut self, v: Option<usize>) {
        self.detail_mut().line = v;
    }
    pub fn set_column(&mut self, v: Option<usize>) {
        self.detail_mut().column = v;
    }
    pub fn set_echo_position(&mut self, line: usize, column: usize) {
        self.detail_mut().echo = Some((line, column));
    }
    pub fn set_hint(&mut self, v: Option<String>) {
        self.detail_mut().hint = v;
    }
    pub fn set_pre_post_context(&mut self, pre: String, post: String) {
        self.detail_mut().pre_post = Some((pre, post));
    }
    pub fn set_parse_pos(&mut self, pos: usize) {
        self.detail_mut().parse_pos = Some(pos);
    }
    pub fn set_source_file_text(&mut self, file: String, text: String) {
        self.detail_mut().source_file_text = Some((file, text));
    }
    pub fn code(&self) -> Option<RuntimeErrorCode> {
        self.detail()?.code
    }
    pub fn line(&self) -> Option<usize> {
        self.detail()?.line
    }
    pub fn column(&self) -> Option<usize> {
        self.detail()?.column
    }
    pub fn parse_pos(&self) -> Option<usize> {
        self.detail()?.parse_pos
    }
    pub fn source_file(&self) -> Option<&str> {
        let (file, _) = self.detail()?.source_file_text.as_ref()?;
        Some(file)
    }
    pub fn source_text(&self) -> Option<&str> {
        let (_, text) = self.detail()?.source_file_text.as_ref()?;
        Some(text)
    }
    pub fn hint(&self) -> Option<&str> {
        self.detail()?.hint.as_deref()
    }
}

impl std::fmt::Display for ParseFailure {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(&self.message)
    }
}

/// Split a message written in the `"X::Type: text"` convention into the class
/// name and the text. `None` when the message does not follow it.
// Cost: O(n), n = length of the class name.
pub fn split_typed_message_convention(message: &str) -> Option<(&str, &str)> {
    if !message.starts_with("X::") {
        return None;
    }
    let (name, text) = match message.find(": ") {
        Some(i) => (&message[..i], &message[i + 2..]),
        None => (message, message),
    };
    // Every `::`-separated segment has to look like a type name, so an
    // ordinary sentence that merely opens with `X::` is left alone.
    let well_formed = crate::qualified::text_segments(name).all(|seg| {
        seg.starts_with(|c: char| c.is_ascii_uppercase())
            && seg.chars().all(|c| c.is_ascii_alphanumeric() || c == '_')
    });
    well_formed.then_some((name, text))
}
