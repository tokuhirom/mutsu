//! `ValueRepr` -> `NanBox` packing (the future constructor-shim bodies).

use super::*;

impl NanBox {
    /// The word of a generic range box.
    // Cost: O(1), one allocation.
    pub(in crate::value) fn from_generic_range(range: GenericRangeBox) -> Self {
        NanBox(pack_arc(Kind::GenericRange, Arc::new(range)))
    }

    /// Pack a `ValueRepr` into one word, taking ownership of its payloads.
    /// Lossless: `into_repr` returns an equivalent `ValueRepr` (pointer
    /// payloads identical, multi-field payloads moved through one heap box).
    /// A `Uni` word built straight from its data: one `Gc` node holding the
    /// form and the codepoint store inline (#8673).
    // Cost: O(1) (one allocation).
    #[inline]
    pub(in crate::value) fn from_uni(u: UniData) -> NanBox {
        NanBox(pack_gc(Kind::Uni, crate::gc::Gc::new(u)))
    }

    /// The word of an `Int`: packed inline when it fits the 48-bit payload,
    /// boxed otherwise. The inline case is a shift and a mask, so it does not
    /// go through [`Self::from_repr`]'s full encode (#19294).
    // Cost: O(1); one allocation for a value outside the 48-bit range.
    #[inline(always)]
    pub(in crate::value) fn from_int(v: i64) -> NanBox {
        if small_int_fits(v) {
            NanBox(pack_small_int(v))
        } else {
            Self::from_repr(ValueRepr::Int(v))
        }
    }

    /// The word of a fresh object node: [`Self::from_repr`]'s `Instance`
    /// arm without the dispatch over every variant (#22816).
    // Cost: O(1).
    #[inline]
    pub(in crate::value) fn from_instance(
        attributes: crate::gc::Gc<crate::value::InstanceAttrs>,
    ) -> NanBox {
        NanBox(pack_gc(Kind::Instance, attributes))
    }

    /// [`Self::from_instance`], `$`-itemized.
    // Cost: O(1).
    #[inline]
    pub(in crate::value) fn from_itemized_instance(
        attributes: crate::gc::Gc<crate::value::InstanceAttrs>,
    ) -> NanBox {
        NanBox(pack_gc(Kind::InstanceItemized, attributes))
    }

    pub(in crate::value) fn from_repr(repr: ValueRepr) -> NanBox {
        let word = match repr {
            ValueRepr::Int(v) => {
                if small_int_fits(v) {
                    pack_small_int(v)
                } else {
                    pack_arc(Kind::IntBoxed, Arc::new(v))
                }
            }
            ValueRepr::Num(f) => pack_num(f),
            ValueRepr::Str(s) => pack_arc(Kind::Str, s),
            ValueRepr::Regex(s) => pack_arc(Kind::Regex, s),
            ValueRepr::BigInt(n) => pack_arc(Kind::BigInt, n),
            ValueRepr::Bool(b) => pack_inline(Kind::Bool, b as u32),
            ValueRepr::Nil => pack_inline(Kind::Nil, 0),
            ValueRepr::Whatever => pack_inline(Kind::Whatever, 0),
            ValueRepr::HyperWhatever => pack_inline(Kind::HyperWhatever, 0),
            ValueRepr::Package(sym) => pack_inline(Kind::Package, sym.id()),
            ValueRepr::Range(a, b) => pack_arc(Kind::Range, Arc::new(I64Pair(a, b))),
            ValueRepr::RangeExcl(a, b) => pack_arc(Kind::RangeExcl, Arc::new(I64Pair(a, b))),
            ValueRepr::RangeExclStart(a, b) => {
                pack_arc(Kind::RangeExclStart, Arc::new(I64Pair(a, b)))
            }
            ValueRepr::RangeExclBoth(a, b) => {
                pack_arc(Kind::RangeExclBoth, Arc::new(I64Pair(a, b)))
            }
            ValueRepr::Rat(n, d) => pack_arc(Kind::Rat, Arc::new(I64Pair(n, d))),
            ValueRepr::FatRat(n, d) => pack_arc(Kind::FatRat, Arc::new(I64Pair(n, d))),
            ValueRepr::BigRat(n, d, is_fat) => {
                pack_arc(Kind::BigRat, Arc::new(BigRatBox(*n, *d, is_fat)))
            }
            ValueRepr::Complex(re, im) => pack_arc(Kind::Complex, Arc::new(F64Pair(re, im))),
            ValueRepr::GenericRange {
                start,
                end,
                written,
                excl_start,
                excl_end,
            } => pack_arc(
                Kind::GenericRange,
                Arc::new(GenericRangeBox {
                    start,
                    end,
                    written,
                    excl_start,
                    excl_end,
                }),
            ),
            ValueRepr::Array(data, kind) => pack_gc(
                match kind {
                    ArrayKind::List => Kind::ArrayList,
                    ArrayKind::Array => Kind::ArrayArray,
                    ArrayKind::ItemList => Kind::ArrayItemList,
                    ArrayKind::ItemArray => Kind::ArrayItemArray,
                    ArrayKind::Shaped => Kind::ArrayShaped,
                    ArrayKind::ItemShaped => Kind::ArrayItemShaped,
                    ArrayKind::Lazy => Kind::ArrayLazy,
                },
                data,
            ),
            ValueRepr::VmArray(data) => pack_gc(Kind::VmArray, data),
            ValueRepr::VmIterBuf(data) => pack_gc(Kind::VmIterBuf, data),
            ValueRepr::SlipShared(data, itemized) => pack_gc(
                if itemized {
                    Kind::SlipSharedItemized
                } else {
                    Kind::SlipShared
                },
                data,
            ),
            ValueRepr::VmHash(data) => pack_gc(Kind::VmHash, data),
            ValueRepr::BufStorage(data) => pack_gc(Kind::BufStorage, data),
            ValueRepr::Hash(data, itemized) => pack_gc(
                if itemized {
                    Kind::HashItemized
                } else {
                    Kind::HashPlain
                },
                data,
            ),
            ValueRepr::Set(data, mutable) => {
                pack_gc(if mutable { Kind::SetMut } else { Kind::SetImm }, data)
            }
            ValueRepr::Bag(data, mutable) => {
                pack_gc(if mutable { Kind::BagMut } else { Kind::BagImm }, data)
            }
            ValueRepr::Mix(data, mutable) => {
                pack_gc(if mutable { Kind::MixMut } else { Kind::MixImm }, data)
            }
            ValueRepr::Pair(data) => pack_gc(Kind::Pair, data),
            ValueRepr::ValuePair(data) => pack_gc(Kind::ValuePair, data),
            ValueRepr::Enum {
                enum_type,
                key,
                value,
                index,
            } => pack_arc(
                Kind::Enum,
                Arc::new(EnumBox {
                    enum_type,
                    key,
                    value,
                    index,
                }),
            ),
            ValueRepr::Routine {
                package,
                name,
                is_regex,
                captured_regex,
            } => pack_arc(
                Kind::Routine,
                Arc::new(RoutineBox {
                    package,
                    name,
                    is_regex,
                    captured_regex,
                }),
            ),
            ValueRepr::RegexWithAdverbs(adv) => pack_arc(Kind::RegexWithAdverbs, Arc::new(*adv)),
            ValueRepr::RegexCaptured(data) => pack_arc(Kind::RegexCaptured, data),
            ValueRepr::Sub(data) => pack_gc(Kind::Sub, data),
            ValueRepr::WeakSub(w) => pack_weak(Kind::WeakSub, w),
            ValueRepr::Instance {
                class_name,
                attributes,
                id,
            } => {
                // The variant's copies must mirror the pointee (rebless goes
                // through `instance_sharing_cell`, which forks the node when
                // the class differs) — the pointee is the single stored source.
                debug_assert_eq!(
                    attributes.class_name(),
                    class_name,
                    "Instance class_name diverged from its InstanceAttrs"
                );
                debug_assert_eq!(
                    attributes.id, id,
                    "Instance id diverged from its InstanceAttrs"
                );
                pack_gc(Kind::Instance, attributes)
            }
            ValueRepr::Match(node) => pack_gc(Kind::Match, node),
            ValueRepr::Junction { kind, values } => pack_arc(
                match kind {
                    JunctionKind::Any => Kind::JunctionAny,
                    JunctionKind::All => Kind::JunctionAll,
                    JunctionKind::One => Kind::JunctionOne,
                    JunctionKind::None => Kind::JunctionNone,
                },
                values,
            ),
            ValueRepr::Seq(items) => pack_arc(Kind::Seq, items),
            ValueRepr::HyperSeq(items) => pack_arc(Kind::HyperSeq, items),
            ValueRepr::RaceSeq(items) => pack_arc(Kind::RaceSeq, items),
            ValueRepr::Slip(items, itemized) => pack_arc(
                if itemized {
                    Kind::SlipItemized
                } else {
                    Kind::Slip
                },
                items,
            ),
            ValueRepr::LazyList(l) => pack_gc(Kind::LazyList, l),
            ValueRepr::Version {
                parts,
                plus,
                minus,
                text,
            } => pack_arc(
                Kind::Version,
                Arc::new(VersionBox {
                    parts,
                    plus,
                    minus,
                    text,
                }),
            ),
            ValueRepr::Promise(p) => pack_gc(Kind::Promise, p.inner),
            ValueRepr::Channel(c) => pack_gc(Kind::Channel, c.inner),
            ValueRepr::Mixin(inner, overrides) => {
                pack_arc(Kind::Mixin, Arc::new(MixinBox(inner, overrides)))
            }
            ValueRepr::Capture { positional, named } => {
                pack_arc(Kind::Capture, Arc::new(CaptureBox { positional, named }))
            }
            ValueRepr::VarRef {
                name,
                value,
                index,
                slot,
                declared,
            } => pack_arc(
                Kind::VarRef,
                Arc::new(VarRefBox {
                    name,
                    value: *value,
                    index,
                    slot,
                    declared,
                }),
            ),
            ValueRepr::Uni(u) => pack_gc(Kind::Uni, u),
            ValueRepr::RakuAst(n) => pack_arc(Kind::RakuAst, Arc::new(*n)),
            ValueRepr::Proxy {
                fetcher,
                storer,
                subclass,
                decontainerized,
                var_object,
            } => pack_arc(
                Kind::Proxy,
                Arc::new(ProxyBox {
                    fetcher,
                    storer,
                    subclass,
                    decontainerized,
                    var_object,
                }),
            ),
            ValueRepr::ParametricRole {
                base_name,
                type_args,
            } => pack_arc(
                Kind::ParametricRole,
                Arc::new(ParametricRoleBox {
                    base_name,
                    type_args,
                }),
            ),
            ValueRepr::CustomType(d) => pack_arc(Kind::CustomType, Arc::new(*d)),
            ValueRepr::CustomTypeInstance(d) => pack_arc(Kind::CustomTypeInstance, Arc::new(*d)),
            ValueRepr::Scalar(inner) => pack_arc(Kind::Scalar, Arc::new(*inner)),
            ValueRepr::ContainerRef(cell, flavor) => {
                // The single point every ContainerRef word passes through, so
                // this counts every cell ever made (`CONTAINER_CELLS`,
                // a `MUTSU_VM_STATS` statistic).
                note_container_cell();
                pack_gc(
                    match flavor {
                        ContainerRefFlavor::Plain => Kind::ContainerRef,
                        ContainerRefFlavor::SharedItemized => Kind::ContainerRefItemized,
                        ContainerRefFlavor::BoundItemized => Kind::ContainerRefBoundItemized,
                        ContainerRefFlavor::BoundDecont => Kind::ContainerRefBoundDecont,
                    },
                    cell,
                )
            }
            ValueRepr::ContainerView(cell) => pack_gc(Kind::ContainerView, cell),
            ValueRepr::LazyThunk(t) => pack_arc(Kind::LazyThunk, t),
            ValueRepr::HashEntryRef { root, path, eager } => pack_arc(
                Kind::HashEntryRef,
                Arc::new(HashEntryRefBox { root, path, eager }),
            ),
        };
        NanBox(word)
    }
}

/// Process-wide, monotonic count of `ContainerRef` cell words ever packed
/// (bumped at the single NaN-box encode chokepoint for `Kind::ContainerRef`).
/// A statistic only (`MUTSU_VM_STATS`, read by `vm_stats::dump`): a cell no
/// longer spoils the `GetLocal` fast paths, which rely on the ADR-0097 §15 env/slot invariant instead — a
/// slot holding a cell is refused by its own tag test, and no frame's env names
/// a container its slot does not hold.
pub static CONTAINER_CELLS: std::sync::atomic::AtomicU32 = std::sync::atomic::AtomicU32::new(0);

/// Record one `ContainerRef` cell creation (see `CONTAINER_CELLS`).
// Cost: O(1).
#[inline]
pub fn note_container_cell() {
    CONTAINER_CELLS.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
}

#[cfg(test)]
mod from_uni_tests {
    use super::*;

    /// A Uni built straight into its node reads back exactly as one built
    /// through the repr: the same form, the same codepoints, and one store
    /// shared between clones.
    #[test]
    fn from_uni_matches_the_boxed_repr() {
        for form in ["", "NFD", "NFC", "NFKD", "NFKC"] {
            let direct = Value(NanBox::from_uni(UniData::new(form, vec![104, 233])));
            let boxed = Value::from_repr(ValueRepr::Uni(crate::gc::Gc::new(UniData::new(
                form,
                vec![104, 233],
            ))));
            let (ValueView::Uni(a), ValueView::Uni(b)) = (direct.view(), boxed.view()) else {
                panic!("both are Uni values");
            };
            assert_eq!(&*a.form, &*b.form);
            assert_eq!(a.codepoints(), b.codepoints());
            let copy = direct.clone();
            let ValueView::Uni(c) = copy.view() else {
                panic!("a clone is a Uni");
            };
            assert!(std::ptr::eq(a, c));
        }
    }
}
