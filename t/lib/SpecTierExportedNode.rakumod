# ADR-22739 fixture: an exported class named inside another class's methods
# (LeftistHeap's `HeapNode`), whose export binds its term name too.
class SpecTierNode is export {
    has $.value;
}
class SpecTierMaker is export {
    method make($v) { SpecTierNode.new(value => $v) }
    method store($v) { $!last = SpecTierNode.new(value => $v); self }
    has $.last;
}
