//! The collected output of a child process (`run(..., :out)`), as an
//! `IO::Pipe` reads it.
//!
//! The output is kept as bytes until something reads text: only then is it
//! decoded with the pipe's `:enc`, so a `:bin` pipe answers what the child
//! wrote and a text one reports malformed bytes. The first text read decodes
//! all that is left, once, and later ones advance through that text.

use crate::value::RuntimeError;

enum Content {
    Bytes(Vec<u8>),
    Text(String),
}

pub(crate) struct PipeBuffer {
    content: Content,
    cursor: usize,
    pub(crate) closed: bool,
}

impl PipeBuffer {
    pub(crate) fn new(bytes: Vec<u8>) -> Self {
        Self {
            content: Content::Bytes(bytes),
            cursor: 0,
            closed: false,
        }
    }

    /// Whether everything was read.
    // Cost: O(1).
    pub(crate) fn at_end(&self) -> bool {
        self.rest_bytes().is_empty()
    }

    /// The unread bytes (of the UTF-8 text once a text read decoded them).
    // Cost: O(1).
    pub(crate) fn rest_bytes(&self) -> &[u8] {
        match &self.content {
            Content::Bytes(bytes) => &bytes[self.cursor..],
            Content::Text(text) => &text.as_bytes()[self.cursor..],
        }
    }

    /// Take the unread bytes.
    // Cost: O(n), n = bytes left.
    pub(crate) fn take_bytes(&mut self) -> Vec<u8> {
        let rest = self.rest_bytes().to_vec();
        self.content = Content::Bytes(Vec::new());
        self.cursor = 0;
        rest
    }

    /// The unread text, decoded by `decode` if this is the first text read.
    // Cost: O(n) for the first text read, n = bytes left; O(1) afterwards.
    pub(crate) fn rest_text(
        &mut self,
        decode: impl FnOnce(&[u8]) -> Result<String, RuntimeError>,
    ) -> Result<&str, RuntimeError> {
        if let Content::Bytes(bytes) = &self.content {
            self.content = Content::Text(decode(&bytes[self.cursor..])?);
            self.cursor = 0;
        }
        match &self.content {
            Content::Text(text) => Ok(&text[self.cursor..]),
            Content::Bytes(_) => Ok(""),
        }
    }

    /// Mark `n` bytes of what [`Self::rest_text`] answered as read.
    // Cost: O(1).
    pub(crate) fn advance(&mut self, n: usize) {
        self.cursor += n;
    }
}
