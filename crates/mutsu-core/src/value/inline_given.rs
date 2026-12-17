use super::Value;

/// The saved dynamic state of a slot-backed given body. A suspended gather
/// stores these records with its coroutine so execution can resume at the
/// instruction following `take` while still inside the body.
#[derive(Debug, Clone)]
pub struct InlineGivenScope {
    pub slot: usize,
    pub stack_base: usize,
    pub saved_topic_source: Option<String>,
    pub saved_container_source: Option<String>,
    pub saved_when: bool,
    pub mirror: Option<Option<Value>>,
    /// The ip of a catching ladder's `GivenEnter` (ADR-22515 D4).
    pub ladder_ip: Option<u32>,
}
