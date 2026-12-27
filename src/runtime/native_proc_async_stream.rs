//! The output side of a running `Proc::Async`: how a stream is read
//! (`:bin`, `:enc`, `:translate-nl`), decoded, and delivered to the Supplies
//! tapped on it.

use crate::builtins::stream_decoder::{ChunkDecoder, Codec};
use crate::runtime::native_methods::SupplyEvent;
use crate::value::{AttrMap, RuntimeError, Value, ValueView};
use std::sync::atomic::{AtomicBool, Ordering};

/// How one output stream (`stdout` or `stderr`) is delivered.
pub(super) struct StreamOptions {
    /// `:bin`: chunks are `Buf`s.
    pub(super) bin: bool,
    /// `:translate-nl`: a `\r\n` arrives as `\n`.
    pub(super) translate_nl: bool,
    codec: Codec,
}

impl StreamOptions {
    /// The options of `stream`: those its accessor was called with, else the
    /// constructor's.
    // Cost: O(1).
    pub(super) fn of(attrs: &AttrMap, stream: &str) -> Self {
        let translate_nl = attrs
            .get(format!("{stream}_nl"))
            .or_else(|| attrs.get("translate-nl"))
            .is_none_or(Value::truthy);
        let enc = attrs
            .get(format!("{stream}_enc"))
            .or_else(|| attrs.get("enc"))
            .map(Value::to_string_value);
        StreamOptions {
            bin: attrs
                .get(format!("{stream}_mode"))
                .is_some_and(|mode| matches!(mode.view(), ValueView::Str(s) if s.as_str() == "bin")),
            translate_nl,
            codec: enc
                .and_then(|enc| Codec::from_label(&enc))
                .unwrap_or(Codec::Utf8),
        }
    }

    /// Keep what `.stdout(:enc, :translate-nl)` was called with for `start`.
    // Cost: O(a), a = arguments.
    pub(super) fn record(attrs: &mut AttrMap, stream: &str, args: &[Value]) {
        if let Some(enc) = crate::runtime::call_helpers::named_value(args, "enc") {
            attrs.insert(format!("{stream}_enc"), Value::str(enc.to_string_value()));
        }
        if let Some(nl) = crate::runtime::call_helpers::named_value(args, "translate-nl") {
            attrs.insert(format!("{stream}_nl"), Value::truth(nl.truthy()));
        }
    }
}

/// The exception a stream's Supply quits with when `error` ended the
/// decoding of it.
// Cost: O(n), n = the message's length.
pub(super) fn decode_quit_reason(error: RuntimeError) -> Value {
    let message = Value::str(error.message.to_string());
    let mut attrs = std::collections::HashMap::new();
    attrs.insert("payload".to_string(), message.clone());
    attrs.insert("message".to_string(), message);
    Value::make_instance(crate::sym!("X::AdHoc"), attrs)
}

/// Decode all of `raw`: the text up to the first malformed chunk, and the
/// exception the stream quits with if there is one.
// Cost: O(n), n = raw.len().
pub(super) fn decode_whole(raw: &[u8], codec: Codec, translate_nl: bool) -> (String, Option<Value>) {
    let mut decoder = ChunkDecoder::new(codec, translate_nl);
    let mut text = String::new();
    for chunk in raw.chunks(4096) {
        match decoder.feed(chunk) {
            Ok(more) => text.push_str(&more),
            Err(e) => return (text, Some(decode_quit_reason(e))),
        }
    }
    match decoder.finish() {
        Ok(more) => {
            text.push_str(&more);
            (text, None)
        }
        Err(e) => (text, Some(decode_quit_reason(e))),
    }
}

/// Read one output stream of a child to its end, delivering each chunk to
/// `sinks` as it arrives. Answers the text delivered; the raw bytes are kept
/// for the taps made after `start` (`replay_proc_output`).
// Cost: O(n), n = bytes the child writes to the stream.
pub(super) fn read_output_stream(
    reader: Box<dyn std::io::Read + Send>,
    sinks: &ChunkSinks,
    options: &StreamOptions,
    sid: Option<u64>,
    merged_quit: &AtomicBool,
) -> String {
    use crate::runtime::native_methods::{forward_stream_bytes, is_stream_forwarded};
    let mut collected = String::new();
    let mut raw: Vec<u8> = Vec::new();
    let mut text = ProcTextStream::new(options);
    let mut quit = false;
    crate::runtime::proc_spawn::pump_pipe(reader, || false, |chunk| {
        raw.extend_from_slice(chunk);
        if let Some(sid) = sid {
            forward_stream_bytes(sid, &raw, false);
        }
        if options.bin {
            if !sinks.is_empty() {
                sinks.emit(make_buf_value(chunk));
            }
        } else if !quit && let Err(e) = text.feed(chunk, sinks, &mut collected) {
            sinks.quit(decode_quit_reason(e), merged_quit);
            quit = true;
        }
        // Who reads the stream's descriptor gets its bytes, text or not.
        !quit || sid.is_some_and(is_stream_forwarded)
    });
    if !quit {
        match text.finish(sinks, &mut collected) {
            Ok(()) => sinks.stream_done(),
            Err(e) => sinks.quit(decode_quit_reason(e), merged_quit),
        }
    }
    if let Some(sid) = sid {
        forward_stream_bytes(sid, &raw, true);
        crate::runtime::native_methods::set_supply_collected_bytes(sid, raw);
    }
    collected
}

/// Create a `Buf[uint8]` Value from raw bytes, the type rakudo delivers for a
/// process stream's `:bin` chunks (#16150).
pub(super) fn make_buf_value(bytes: &[u8]) -> Value {
    crate::value::value_buf::make_buf_from_bytes(crate::sym!("Buf[uint8]"), bytes)
}

/// The Supply channels one Proc::Async reader thread emits its decoded chunks to.
///
/// `stream` is the reader's own per-stream Supply (`.stdout` / `.stderr`).
/// `merged` is the process-wide `.Supply`, which **both** reader threads feed —
/// that is what makes `whenever $proc { ... }` a genuine live merge of the two
/// streams rather than something only reconstructible after the child exits.
///
/// The merged stream's `Done` is deliberately NOT sent from a reader: the merge
/// ends only once *both* readers have finished, so the `proc-wait` thread sends
/// it after joining them (see [`crate::runtime::Interpreter::native_proc_async_mut`]).
pub(super) struct ChunkSinks {
    pub(super) stream: Option<crate::runtime::native_methods::supply_channel::SupplySender>,
    pub(super) merged: Option<crate::runtime::native_methods::supply_channel::SupplySender>,
}

impl ChunkSinks {
    fn is_empty(&self) -> bool {
        self.stream.is_none() && self.merged.is_none()
    }

    fn emit(&self, value: Value) {
        if let Some(tx) = &self.merged {
            let _ = tx.send(SupplyEvent::Emit(value.clone()));
        }
        if let Some(tx) = &self.stream {
            let _ = tx.send(SupplyEvent::Emit(value));
        }
    }

    /// An encoding error ends both the per-stream and the merged view of this
    /// reader. The merged `quit` is recorded in `merged_quit` so `proc-wait`
    /// knows not to follow it with a `Done`.
    fn quit(&self, reason: Value, merged_quit: &AtomicBool) {
        if let Some(tx) = &self.merged {
            merged_quit.store(true, Ordering::Release);
            let _ = tx.send(SupplyEvent::Quit(reason.clone()));
        }
        if let Some(tx) = &self.stream {
            let _ = tx.send(SupplyEvent::Quit(reason));
        }
    }

    /// End this reader's own per-stream Supply. The merged Supply outlives it.
    fn stream_done(&self) {
        if let Some(tx) = &self.stream {
            let _ = tx.send(SupplyEvent::Done);
        }
    }
}

/// The text side of one Proc::Async output stream: the shared chunk decoder
/// (`crate::builtins::stream_decoder::ChunkDecoder`, #11783) over the bytes
/// the reader thread has read so far. A final grapheme is held back and
/// flushed alone once the stream ends -- `printf "abc"; sleep 1; printf
/// "def"` yields `"ab"`, `"cde"`, `"f"`; a chunk ending in a newline is
/// delivered whole, which keeps line-oriented output streaming
/// (`roast/S17-procasync/kill.t`). A malformed byte, or an incomplete sequence at the end of the stream, quits
/// the supply and drops whatever is held (roast S17-procasync/encoding.t).
struct ProcTextStream {
    decoder: ChunkDecoder,
}

impl ProcTextStream {
    // Cost: O(1).
    fn new(options: &StreamOptions) -> Self {
        ProcTextStream {
            decoder: ChunkDecoder::new(options.codec, options.translate_nl),
        }
    }

    /// Decode a read and deliver the text that is final. The error is the
    /// decoder's: the caller quits the supply with it.
    // Cost: O(n), n = bytes read.
    fn feed(
        &mut self,
        new: &[u8],
        sinks: &ChunkSinks,
        collected: &mut String,
    ) -> Result<(), RuntimeError> {
        send_chunk(self.decoder.feed(new)?, sinks, collected);
        Ok(())
    }

    /// The stream has ended: deliver the held-back text. An error when bytes
    /// that do not form a whole character are left over.
    // Cost: O(n), n = bytes held back.
    fn finish(&mut self, sinks: &ChunkSinks, collected: &mut String) -> Result<(), RuntimeError> {
        send_chunk(self.decoder.finish()?, sinks, collected);
        Ok(())
    }
}

/// Deliver one decoded chunk to the supplies and to the whole-run `collected`
/// string the post-exit replay reads back.
///
/// NFC-normalized, for the reason `news/2026-08/decoded-strings-are-nfc.md`
/// gives: a Raku `Str` is NFG, so text decoded from bytes must compare equal to
/// the same text written as a literal. Chunk-at-a-time normalization is only
/// sound *because* of the final-grapheme holdback — no grapheme spans two
/// chunks, so normalizing each one gives the same answer as normalizing the
/// whole stream. (`is_nfc_quick` inside makes this free for ASCII output.)
fn send_chunk(text: String, sinks: &ChunkSinks, collected: &mut String) {
    if text.is_empty() {
        return;
    }
    sinks.emit(Value::str(text.clone()));
    collected.push_str(&text);
}
