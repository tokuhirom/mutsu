//! What a finished child left in one of its output pipes, and how far a
//! program has read it.

use crate::value::RuntimeError;

/// One captured pipe. The bytes stay as the child wrote them until a text
/// read decodes them in the pipe's encoding.
pub(crate) struct IoPipeState {
    bytes: Vec<u8>,
    /// Bytes read so far; all of them once `text` is there.
    pos: usize,
    /// The bytes from the first text read on, decoded, and how much of that
    /// has been read.
    text: Option<(String, usize)>,
    pub(crate) closed: bool,
    /// What `.encoding(...)` set, in place of the `:enc` of the call.
    pub(crate) encoding: Option<String>,
}

impl IoPipeState {
    // Cost: O(1).
    pub(crate) fn new(bytes: Vec<u8>) -> Self {
        Self {
            bytes,
            pos: 0,
            text: None,
            closed: false,
            encoding: None,
        }
    }

    // Cost: O(1).
    pub(crate) fn at_end(&self) -> bool {
        match &self.text {
            Some((text, at)) => *at >= text.len(),
            None => self.pos >= self.bytes.len(),
        }
    }

    /// The bytes not read yet, up to `limit` of them. After a text read they
    /// are those of the text that is left, through `encode`.
    // Cost: O(n), n = bytes left.
    pub(crate) fn take_bytes(
        &mut self,
        limit: Option<usize>,
        encode: impl FnOnce(&str) -> Result<Vec<u8>, RuntimeError>,
    ) -> Result<Vec<u8>, RuntimeError> {
        if let Some((text, at)) = &self.text {
            self.bytes = encode(&text[*at..])?;
            self.pos = 0;
            self.text = None;
        }
        let end = match limit {
            Some(limit) => self.pos.saturating_add(limit).min(self.bytes.len()),
            None => self.bytes.len(),
        };
        let taken = self.bytes[self.pos..end].to_vec();
        self.pos = end;
        Ok(taken)
    }

    /// Read text: `split` gets what is left, decoded, and answers how many
    /// bytes of it are read.
    // Cost: O(n) for the first text read, n = bytes left; then that of `split`.
    pub(crate) fn read_text<T>(
        &mut self,
        decode: impl FnOnce(&[u8]) -> Result<String, RuntimeError>,
        split: impl FnOnce(&str) -> (T, usize),
    ) -> Result<T, RuntimeError> {
        if self.text.is_none() {
            let text = decode(&self.bytes[self.pos..])?;
            self.pos = self.bytes.len();
            self.text = Some((text, 0));
        }
        let Some((text, at)) = &mut self.text else {
            return Err(RuntimeError::new("a pipe lost its text"));
        };
        let (value, read) = split(&text[*at..]);
        *at += read;
        Ok(value)
    }

    /// Everything the child wrote, read or not.
    // Cost: O(1).
    pub(crate) fn all_bytes(&self) -> &[u8] {
        &self.bytes
    }
}

#[cfg(test)]
mod tests {
    use super::IoPipeState;

    #[test]
    fn bytes_and_text_reads_share_one_position() {
        let utf8 = |b: &[u8]| Ok(String::from_utf8_lossy(b).into_owned());
        let mut pipe = IoPipeState::new(b"ab\ncd".to_vec());
        assert_eq!(pipe.take_bytes(Some(1), |_| unreachable!()).unwrap(), b"a");
        let line = pipe
            .read_text(utf8, |t| (t[..1].to_string(), 2))
            .unwrap();
        assert_eq!(line, "b");
        let rest = pipe.take_bytes(None, |t| Ok(t.as_bytes().to_vec())).unwrap();
        assert_eq!(rest, b"cd");
        assert!(pipe.at_end());
    }
}
