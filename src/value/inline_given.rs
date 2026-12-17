use super::Value;

/// The saved dynamic state of a slot-backed given body. A suspended gather
/// stores these records with its coroutine so execution can resume at the
/// instruction following `take` while still inside the body.
#[derive(Debug, Clone)]
pub(crate) struct InlineGivenScope {
    pub(crate) slot: usize,
    pub(crate) stack_base: usize,
    pub(crate) saved_topic_source: Option<String>,
    pub(crate) saved_container_source: Option<String>,
    pub(crate) saved_when: bool,
    pub(crate) mirror: Option<Option<Value>>,
    /// The ip of a catching ladder's `GivenEnter` (ADR-22515 D4).
    pub(crate) ladder_ip: Option<u32>,
}
