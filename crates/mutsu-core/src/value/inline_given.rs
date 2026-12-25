use super::Value;

/// The saved dynamic state of a slot-backed given body. A suspended gather
/// stores these records with its coroutine so execution can resume at the
/// instruction following `take` while still inside the body.
#[derive(Debug, Clone)]
pub struct InlineGivenScope {
    pub slot: usize,
    pub stack_base: usize,
    pub saved_topic_source: TopicSource,
    pub saved_container_source: Option<String>,
    pub saved_when: bool,
    pub mirror: Option<Option<Value>>,
    /// The ip of a catching ladder's `GivenEnter` (ADR-22515 D4).
    pub ladder_ip: Option<u32>,
}

/// Where a topic comes from, saved while an inner topic hides it: the variable
/// it aliases, and the name of the container it is an element of.
#[doc(hidden)]
#[derive(Clone, Debug, Default)]
pub struct TopicSource {
    pub var: Option<String>,
    pub owner: Option<std::sync::Arc<str>>,
    pub copied_pair_body: usize,
    pub element: Option<TopicElement>,
}

/// The array element a `.map` block's `$_` was bound to by value.
#[derive(Debug, Clone)]
pub struct TopicElement {
    pub array: super::Value,
    pub index: usize,
    /// The address of the `CompiledCode` of the block: another body's `$_`
    /// is another topic.
    pub code: usize,
}
