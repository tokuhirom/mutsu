//! How the output streams of a `Proc::Async` reach the taps made on them
//! before `.start`.
//!
//! Each such tap drains the stream's channel as the reader threads produce
//! chunks, on the act-loop pump that ordinary channel-backed supplies (signals,
//! sockets) use. A tap made on a Supply fetched before `.start` and tapped after
//! it is served by the replay when the process is awaited.

use super::native_methods::supply_channel::supply_event_channel;
use super::native_methods::{
    ActLoop, ActLoopCompletion, SupplyEvent, get_supply_enc, register_act_loop_close,
    reserve_whenever_channels, supply_channel_map, supply_taps, take_supply_channel,
};
use super::*;
use crate::value::SharedPromise;

/// Why the process of each stream did not start, by the stream's id.
fn unstarted_streams() -> &'static std::sync::Mutex<HashMap<u64, String>> {
    static MAP: std::sync::OnceLock<std::sync::Mutex<HashMap<u64, String>>> =
        std::sync::OnceLock::new();
    MAP.get_or_init(|| std::sync::Mutex::new(HashMap::new()))
}

/// The exception that the stream `sid` has quit with because its process did not
/// start, for a tap made after that.
// Cost: O(m), m = the message's length.
pub(super) fn unstarted_stream_reason(sid: u64) -> Option<Value> {
    let message = unstarted_streams().lock().ok()?.get(&sid)?.clone();
    Some(super::native_proc_async_stream::decode_quit_reason(RuntimeError::new(message)))
}

impl Interpreter {
    /// Give every tap on the streams `sids` an act loop of its own, over its
    /// own subscriber (ADR-0074), and answer their completions.
    ///
    /// The body of a `whenever` of the running `react` is left to the react's
    /// drive loop: it shares its lexicals with the sibling `whenever`s through
    /// that loop's single thread. A stream in an `:enc` that the reader thread
    /// has no codec for, an `Encoding` of the program's own, is left to the
    /// replay, which decodes it whole.
    // Cost: O(t), t = the taps.
    pub(super) fn serve_proc_taps(&mut self, sids: [Option<u64>; 3]) -> Vec<ActLoopCompletion> {
        let in_react =
            !self.async_state.supply_emit_buffer.is_empty() || self.async_state.react_active > 0;
        let mut served = Vec::new();
        for sid in sids.into_iter().flatten() {
            if get_supply_enc(sid)
                .is_some_and(|enc| crate::builtins::stream_decoder::Codec::from_label(&enc).is_none())
            {
                continue;
            }
            let (whenevers, taps): (Vec<_>, Vec<_>) = supply_taps(sid)
                .into_iter()
                .partition(|tap| in_react && tap.of_whenever);
            if taps.is_empty() {
                continue;
            }
            // Every subscriber exists before the first tap runs. The taps' own
            // come first: `take_supply_channel` would hand them the ones
            // reserved for the `whenever`s, which then subscribed after the
            // pump had begun and missed what it had delivered.
            let served_taps: Vec<_> = taps
                .into_iter()
                .filter_map(|tap| Some((tap, take_supply_channel(sid)?)))
                .collect();
            reserve_whenever_channels(sid, whenevers.len());
            for (tap, rx) in served_taps {
                let close_flag = rx.close_flag();
                let close_id = register_act_loop_close(close_flag.clone());
                // Consumer-side tap callback: raku does not route its failure
                // to its own quit handler, so no producer id.
                served.push(
                    ActLoop {
                        done_cb: tap.done,
                        // A stream that quits a tap without a handler ends the
                        // program, as in rakudo.
                        quit_cb: Some(tap.quit.unwrap_or_else(Self::unhandled_quit_handler)),
                        close: Some((close_id, close_flag)),
                        is_lines: tap.lines_chomp.is_some(),
                        line_chomp: tap.lines_chomp.unwrap_or(true),
                        ..ActLoop::new(self.fork_for_callback(), tap.callback)
                    }
                    .start(rx, None),
                );
            }
        }
        served
    }

    /// The process did not start because of `os_error` (an `X::OS`): quit the
    /// streams `sids`, and answer the start promise, which breaks once the taps
    /// have seen the quit.
    // Cost: O(t), t = the taps.
    pub(super) fn quit_unstarted_streams(
        &mut self,
        sids: [Option<u64>; 3],
        os_error: Value,
    ) -> SharedPromise {
        let mut senders = Vec::new();
        for sid in sids.into_iter().flatten() {
            let (tx, rx) = supply_event_channel();
            if let Ok(mut map) = supply_channel_map().lock() {
                map.insert(sid, rx);
            }
            senders.push(tx);
        }
        let served = self.serve_proc_taps(sids);
        let message = match os_error.view() {
            ValueView::Instance { attributes, .. } => {
                attributes.as_map().get("message").map(Value::to_string_value)
            }
            _ => None,
        }
        .unwrap_or_default();
        if let Ok(mut map) = unstarted_streams().lock() {
            map.extend(sids.into_iter().flatten().map(|sid| (sid, message.clone())));
        }
        let reason = super::native_proc_async_stream::decode_quit_reason(RuntimeError::new(message));
        for tx in senders {
            let _ = tx.send(SupplyEvent::Quit(reason.clone()));
        }
        let promise = SharedPromise::new();
        let broken = promise.clone();
        let settle = {
            let os_error = os_error.clone();
            move || {
                for tap in served {
                    tap.wait();
                }
                broken.break_with(os_error, String::new(), String::new());
            }
        };
        if crate::runtime::builtins_system::try_spawn_gc_helper_thread("proc-quit", settle).is_err() {
            promise.break_with(os_error, String::new(), String::new());
        }
        promise
    }
}
