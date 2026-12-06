//! Ordered registration effects of one precompiled module mainline.
//!
//! The compiled entry is written before its mainline runs. A successful first
//! run records the static candidate keys it installed in a checksum-bound
//! sidecar; a later load offers each record only at that declaration opcode.
//! Dynamic or changed contexts continue through ordinary registration.

use std::cell::RefCell;
use std::collections::HashMap;
use std::path::PathBuf;

use crate::opcode::CompiledCode;
use crate::symbol::Symbol;

/// One static multi candidate's observed registry insertion. Type spellings
/// are the resolved constraints on the installed definition, not parser text.
#[derive(Clone, serde::Serialize, serde::Deserialize)]
pub(crate) struct SiteRecord {
    pub(crate) site: u32,
    pub(crate) keys: Vec<Symbol>,
    pub(crate) resolved_types: Vec<Option<String>>,
}

#[derive(serde::Serialize, serde::Deserialize, Default)]
struct RegistrationLog {
    sites: Vec<SiteRecord>,
}

pub(crate) enum Plan {
    Record { source_path: PathBuf, checksum: u64 },
    Replay { sites: HashMap<u32, SiteRecord> },
}

// Cost: O(1) after the first call.
pub(crate) fn enabled() -> bool {
    static ENABLED: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
    *ENABLED.get_or_init(|| std::env::var("MUTSU_REGISTRATION_REPLAY").map_or(true, |v| v != "0"))
}

impl Plan {
    // Cost: O(n), n = size of the stored effect log.
    pub(crate) fn for_entry(source_path: PathBuf, checksum: u64) -> Option<Self> {
        if !enabled() {
            return None;
        }
        let Some(body) = crate::precomp::registration_log::load_registration_log(&source_path, checksum) else {
            return Some(Self::Record { source_path, checksum });
        };
        let log = match bincode::serde::decode_from_slice::<RegistrationLog, _>(
            &body,
            crate::precomp::decode_config(),
        ) {
            Ok((log, _)) => log,
            Err(_) => return Some(Self::Record { source_path, checksum }),
        };
        Some(Self::Replay {
            sites: log.sites.into_iter().map(|s| (s.site, s)).collect(),
        })
    }

    // Cost: O(1).
    pub(crate) fn record(source_path: PathBuf, checksum: u64) -> Option<Self> {
        enabled().then_some(Self::Record { source_path, checksum })
    }
}

struct Frame {
    code: usize,
    plan: Plan,
    recorded: Vec<SiteRecord>,
}

thread_local! {
    static FRAMES: RefCell<Vec<Frame>> = const { RefCell::new(Vec::new()) };
}

// Cost: O(1).
fn code_key(code: &CompiledCode) -> usize {
    std::ptr::from_ref(code) as usize
}

// Cost: O(1) when tracing is off, else O(message length).
pub(crate) fn trace_site(site: u32, what: &str) {
    if crate::runtime::module_bytecode::trace_enabled() {
        eprintln!("precomp registration: site {site}: {what}");
    }
}

/// Open registration recording or replay for one module mainline.
// Cost: O(1).
pub(crate) fn begin_mainline(code: &CompiledCode, plan: Option<Plan>) -> MainlineGuard {
    let Some(plan) = plan else {
        return MainlineGuard { active: false };
    };
    FRAMES.with(|frames| {
        frames.borrow_mut().push(Frame {
            code: code_key(code),
            plan,
            recorded: Vec::new(),
        });
    });
    MainlineGuard { active: true }
}

pub(crate) struct MainlineGuard {
    active: bool,
}

impl MainlineGuard {
    /// Store only a fully successful mainline's complete recording.
    // Cost: O(n), n = recorded effects.
    pub(crate) fn finish(mut self, ok: bool) {
        self.active = false;
        let Some(frame) = FRAMES.with(|frames| frames.borrow_mut().pop()) else {
            return;
        };
        if !ok {
            return;
        }
        if let Plan::Record { source_path, checksum } = frame.plan {
            let log = RegistrationLog { sites: frame.recorded };
            if let Ok(body) = bincode::serde::encode_to_vec(&log, bincode::config::standard()) {
                crate::precomp::registration_log::save_registration_log(&source_path, checksum, &body);
            }
        }
    }
}

impl Drop for MainlineGuard {
    fn drop(&mut self) {
        if self.active {
            FRAMES.with(|frames| frames.borrow_mut().pop());
        }
    }
}

/// Take a record at its own opcode. It cannot be offered twice in one run.
// Cost: O(1).
pub(crate) fn take_site(code: &CompiledCode, site: u32) -> Option<SiteRecord> {
    FRAMES.with(|frames| {
        let mut frames = frames.borrow_mut();
        let frame = frames.last_mut().filter(|f| f.code == code_key(code))?;
        match &mut frame.plan {
            Plan::Replay { sites } => sites.remove(&site),
            Plan::Record { .. } => None,
        }
    })
}

/// Whether this mainline can append an effect to its sidecar.
// Cost: O(1).
pub(crate) fn is_recording(code: &CompiledCode) -> bool {
    FRAMES.with(|frames| {
        frames.borrow().last().is_some_and(|frame| {
            frame.code == code_key(code) && matches!(&frame.plan, Plan::Record { .. })
        })
    })
}

/// Record the effect after the ordinary registrar installed it.
// Cost: O(k), k = candidate keys.
pub(crate) fn record_site(code: &CompiledCode, record: SiteRecord) {
    FRAMES.with(|frames| {
        let mut frames = frames.borrow_mut();
        if let Some(frame) = frames.last_mut().filter(|f| f.code == code_key(code))
            && matches!(&frame.plan, Plan::Record { .. })
        {
            trace_site(record.site, "recorded");
            frame.recorded.push(record);
        }
    });
}
