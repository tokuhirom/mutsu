//! `NanBox` -> `ValueRepr` owned decode (the future `into_repr` seam for
//! owned matches; borrowed reads will go through `view()` guard types).

use super::*;

impl NanBox {
    /// Decode into the working enum, consuming this word's payload ownership
    /// (no refcount traffic for pointer kinds; a shared multi-field box is
    /// cloned, a uniquely-owned one is moved out).
    pub(in crate::value) fn into_repr(self) -> ValueRepr {
        let bits = self.0.get();
        // The payload ownership transfers to the decoded repr below.
        std::mem::forget(self);
        match classify(bits) {
            Classified::Int(v) => ValueRepr::Int(v),
            Classified::Num(f) => ValueRepr::Num(f),
            // SAFETY (all arms): `bits` was packed with exactly this kind ->
            // payload-type mapping (see `encode.rs` / `payload_op`), and the
            // ownership consumed here is the one `forget(self)` released.
            Classified::Kind(kind) => unsafe { decode_kind(kind, bits) },
        }
    }
}

impl NanBox {
    /// The `Str` payload for in-place mutation, when this word is a `Str` and
    /// holds the only reference to its buffer; `None` (nothing touched)
    /// otherwise.
    ///
    /// The word itself is left as it is: the payload allocation does not move,
    /// so the bits stay valid while the body behind them is grown. That is
    /// what lets an append skip the move-out / decode / re-encode / store-back
    /// round trip `into_repr` + `from_repr` would cost.
    // Cost: O(1).
    #[inline]
    pub(in crate::value) fn str_body_mut(&mut self) -> Option<&mut crate::value::StrBody> {
        let bits = self.0.get();
        // A `Str` word is exactly the `Str` kind word with a pointer in its
        // payload bits, so one masked compare answers what `classify` would.
        if bits & !PTR_MASK != word_for_kind(Kind::Str, 0).get() {
            return None;
        }
        // SAFETY: `bits` is a live `Str` word, so its payload is an
        // `Arc<StrBody>` this word owns one strong reference of. The
        // `ManuallyDrop` borrows that reference without consuming it (no
        // refcount change on any path), and `Arc::get_mut` hands out the body
        // only when that reference is the sole one, so the `&mut` cannot alias
        // a read through another holder. The body lives in the allocation the
        // word points at, which outlives the returned borrow of `self`.
        let mut arc = ManuallyDrop::new(unsafe { take_arc::<crate::value::StrBody>(bits) });
        let body: *mut crate::value::StrBody = Arc::get_mut(&mut arc)?;
        Some(unsafe { &mut *body })
    }

    /// The address of this `Str` word's body allocation, the identity a
    /// uniqueness proof is keyed by; `None` for any other word.
    // Cost: O(1).
    #[cfg(feature = "jit")]
    #[inline]
    pub(in crate::value) fn str_body_addr(&self) -> Option<usize> {
        let bits = self.0.get();
        (bits & !PTR_MASK == word_for_kind(Kind::Str, 0).get()).then_some(addr_of_payload(bits))
    }

    /// The `Str` payload for in-place mutation without asking the reference
    /// counts: [`Self::str_body_mut`] minus `Arc::get_mut`'s locked
    /// compare-exchange on the weak count, which dominates a one-byte append.
    ///
    /// # Safety
    /// This word is a `Str` whose body is at `addr`, and the caller has
    /// proven that its `Arc` has no other strong and no weak reference: an
    /// earlier [`Self::str_body_mut`] on this same word succeeded, and since
    /// then nothing could have cloned the word or downgraded the `Arc` (see
    /// ADR-19681 D6 for the one caller and its argument).
    // Cost: O(1).
    #[cfg(feature = "jit")]
    #[inline]
    pub(in crate::value) unsafe fn str_body_mut_proven(
        &mut self,
        addr: usize,
    ) -> &mut crate::value::StrBody {
        let bits = self.0.get();
        debug_assert_eq!(self.str_body_addr(), Some(addr));
        // SAFETY: by the contract, `bits` is a live `Str` word owning one
        // strong reference of an `Arc<StrBody>` that has no other strong or
        // weak reference, so a `&mut` to its body aliases nothing; the body
        // lives in the allocation the word points at, which outlives the
        // returned borrow of `self`.
        let arc = ManuallyDrop::new(unsafe { take_arc::<crate::value::StrBody>(bits) });
        debug_assert!(Arc::strong_count(&arc) == 1 && Arc::weak_count(&arc) == 0);
        let body = Arc::as_ptr(&arc).cast_mut();
        unsafe { &mut *body }
    }
}

/// # Safety
/// `bits` must be a live kind word of kind `kind` whose payload ownership is
/// being consumed exactly once.
unsafe fn decode_kind(kind: Kind, bits: u64) -> ValueRepr {
    match kind {
        Kind::Str => ValueRepr::Str(unsafe { take_arc::<crate::value::StrBody>(bits) }),
        Kind::Regex => ValueRepr::Regex(unsafe { take_arc::<String>(bits) }),
        Kind::BigInt => ValueRepr::BigInt(unsafe { take_arc::<NumBigInt>(bits) }),
        Kind::IntBoxed => ValueRepr::Int(*unsafe { take_arc::<i64>(bits) }),
        Kind::Seq => ValueRepr::Seq(unsafe { take_arc::<crate::value::SeqBody>(bits) }),
        Kind::HyperSeq => ValueRepr::HyperSeq(unsafe { take_arc::<crate::value::SeqBody>(bits) }),
        Kind::RaceSeq => ValueRepr::RaceSeq(unsafe { take_arc::<crate::value::SeqBody>(bits) }),
        Kind::Slip => ValueRepr::Slip(unsafe { take_arc::<Vec<Value>>(bits) }, false),
        Kind::SlipItemized => ValueRepr::Slip(unsafe { take_arc::<Vec<Value>>(bits) }, true),
        Kind::JunctionAny | Kind::JunctionAll | Kind::JunctionOne | Kind::JunctionNone => {
            ValueRepr::Junction {
                kind: match kind {
                    Kind::JunctionAny => JunctionKind::Any,
                    Kind::JunctionAll => JunctionKind::All,
                    Kind::JunctionOne => JunctionKind::One,
                    _ => JunctionKind::None,
                },
                values: unsafe { take_arc::<Vec<Value>>(bits) },
            }
        }
        Kind::Mixin => {
            let b = Arc::unwrap_or_clone(unsafe { take_arc::<MixinBox>(bits) });
            ValueRepr::Mixin(b.0, b.1)
        }
        Kind::Scalar => {
            let v = Arc::unwrap_or_clone(unsafe { take_arc::<Value>(bits) });
            ValueRepr::Scalar(Box::new(v))
        }
        Kind::LazyThunk => ValueRepr::LazyThunk(unsafe { take_arc::<LazyThunkData>(bits) }),
        Kind::RakuAst => {
            let n = Arc::unwrap_or_clone(unsafe { take_arc::<crate::rakuast::RakuAstNode>(bits) });
            ValueRepr::RakuAst(Box::new(n))
        }
        Kind::Uni => ValueRepr::Uni(unsafe { take_gc::<UniData>(bits) }),
        Kind::RegexWithAdverbs => {
            let a = Arc::unwrap_or_clone(unsafe { take_arc::<RegexAdverbs>(bits) });
            ValueRepr::RegexWithAdverbs(Box::new(a))
        }
        Kind::RegexCaptured => {
            ValueRepr::RegexCaptured(unsafe { take_arc::<crate::value::RegexClosure>(bits) })
        }
        Kind::CustomType => {
            let d = Arc::unwrap_or_clone(unsafe { take_arc::<CustomTypeData>(bits) });
            ValueRepr::CustomType(Box::new(d))
        }
        Kind::CustomTypeInstance => {
            let d = Arc::unwrap_or_clone(unsafe { take_arc::<CustomTypeInstanceData>(bits) });
            ValueRepr::CustomTypeInstance(Box::new(d))
        }
        Kind::Range
        | Kind::RangeExcl
        | Kind::RangeExclStart
        | Kind::RangeExclBoth
        | Kind::Rat
        | Kind::FatRat => {
            let p = Arc::unwrap_or_clone(unsafe { take_arc::<I64Pair>(bits) });
            match kind {
                Kind::Range => ValueRepr::Range(p.0, p.1),
                Kind::RangeExcl => ValueRepr::RangeExcl(p.0, p.1),
                Kind::RangeExclStart => ValueRepr::RangeExclStart(p.0, p.1),
                Kind::RangeExclBoth => ValueRepr::RangeExclBoth(p.0, p.1),
                Kind::Rat => ValueRepr::Rat(p.0, p.1),
                _ => ValueRepr::FatRat(p.0, p.1),
            }
        }
        Kind::BigRat => {
            let b = Arc::unwrap_or_clone(unsafe { take_arc::<BigRatBox>(bits) });
            ValueRepr::BigRat(Box::new(b.0), Box::new(b.1), b.2)
        }
        Kind::Complex => {
            let p = Arc::unwrap_or_clone(unsafe { take_arc::<F64Pair>(bits) });
            ValueRepr::Complex(p.0, p.1)
        }
        Kind::Pair => ValueRepr::Pair(unsafe { take_gc::<PairData>(bits) }),
        Kind::ValuePair => ValueRepr::ValuePair(unsafe { take_gc::<PairData>(bits) }),
        Kind::Enum => {
            let e = Arc::unwrap_or_clone(unsafe { take_arc::<EnumBox>(bits) });
            ValueRepr::Enum {
                enum_type: e.enum_type,
                key: e.key,
                value: e.value,
                index: e.index,
            }
        }
        Kind::GenericRange => {
            let g = Arc::unwrap_or_clone(unsafe { take_arc::<GenericRangeBox>(bits) });
            ValueRepr::GenericRange {
                start: g.start,
                end: g.end,
                excl_start: g.excl_start,
                excl_end: g.excl_end,
            }
        }
        Kind::Version => {
            let v = Arc::unwrap_or_clone(unsafe { take_arc::<VersionBox>(bits) });
            ValueRepr::Version {
                parts: v.parts,
                plus: v.plus,
                minus: v.minus,
                text: v.text,
            }
        }
        Kind::Capture => {
            let c = Arc::unwrap_or_clone(unsafe { take_arc::<CaptureBox>(bits) });
            ValueRepr::Capture {
                positional: c.positional,
                named: c.named,
            }
        }
        Kind::VarRef => {
            let r = Arc::unwrap_or_clone(unsafe { take_arc::<VarRefBox>(bits) });
            ValueRepr::VarRef {
                name: r.name,
                value: Box::new(r.value),
                index: r.index,
                slot: r.slot,
                declared: r.declared,
            }
        }
        Kind::Proxy => {
            let p = Arc::unwrap_or_clone(unsafe { take_arc::<ProxyBox>(bits) });
            ValueRepr::Proxy {
                fetcher: p.fetcher,
                storer: p.storer,
                subclass: p.subclass,
                decontainerized: p.decontainerized,
                var_object: p.var_object,
            }
        }
        Kind::ParametricRole => {
            let p = Arc::unwrap_or_clone(unsafe { take_arc::<ParametricRoleBox>(bits) });
            ValueRepr::ParametricRole {
                base_name: p.base_name,
                type_args: p.type_args,
            }
        }
        Kind::Routine => {
            let r = Arc::unwrap_or_clone(unsafe { take_arc::<RoutineBox>(bits) });
            ValueRepr::Routine {
                package: r.package,
                name: r.name,
                is_regex: r.is_regex,
                captured_regex: r.captured_regex,
            }
        }
        Kind::HashEntryRef => {
            let h = Arc::unwrap_or_clone(unsafe { take_arc::<HashEntryRefBox>(bits) });
            ValueRepr::HashEntryRef {
                root: h.root,
                path: h.path,
                eager: h.eager,
            }
        }
        Kind::Sub => ValueRepr::Sub(unsafe { take_gc::<SubData>(bits) }),
        Kind::WeakSub => ValueRepr::WeakSub(unsafe { take_weak::<SubData>(bits) }),
        Kind::LazyList => ValueRepr::LazyList(unsafe { take_gc::<LazyList>(bits) }),
        Kind::ContainerRef | Kind::ContainerRefItemized | Kind::ContainerRefBoundItemized => {
            // SAFETY: all three holder tags pack a Gc<ContainerCell>; the
            // consuming decoder owns exactly the reference reconstructed here.
            let cell = unsafe { take_gc::<crate::value::ContainerCell>(bits) };
            let flavor = match kind {
                Kind::ContainerRefItemized => ContainerRefFlavor::SharedItemized,
                Kind::ContainerRefBoundItemized => ContainerRefFlavor::BoundItemized,
                _ => ContainerRefFlavor::Plain,
            };
            ValueRepr::ContainerRef(cell, flavor)
        }
        Kind::ContainerView => {
            ValueRepr::ContainerView(unsafe { take_gc::<crate::value::ContainerCell>(bits) })
        }
        Kind::Promise => ValueRepr::Promise(SharedPromise {
            inner: unsafe { take_gc::<(Mutex<PromiseState>, Condvar)>(bits) },
        }),
        Kind::Channel => ValueRepr::Channel(SharedChannel {
            inner: unsafe { take_gc::<(Mutex<ChannelState>, Condvar)>(bits) },
        }),
        Kind::Instance => {
            let attributes = unsafe { take_gc::<InstanceAttrs>(bits) };
            ValueRepr::Instance {
                class_name: attributes.class_name(),
                id: attributes.id,
                attributes,
            }
        }
        Kind::ArrayList
        | Kind::ArrayArray
        | Kind::ArrayItemList
        | Kind::ArrayItemArray
        | Kind::ArrayShaped
        | Kind::ArrayLazy => ValueRepr::Array(
            unsafe { take_gc::<ArrayData>(bits) },
            match kind {
                Kind::ArrayList => ArrayKind::List,
                Kind::ArrayArray => ArrayKind::Array,
                Kind::ArrayItemList => ArrayKind::ItemList,
                Kind::ArrayItemArray => ArrayKind::ItemArray,
                Kind::ArrayShaped => ArrayKind::Shaped,
                _ => ArrayKind::Lazy,
            },
        ),
        Kind::VmArray => ValueRepr::VmArray(unsafe { take_gc::<ArrayData>(bits) }),
        Kind::VmIterBuf => ValueRepr::VmIterBuf(unsafe { take_gc::<ArrayData>(bits) }),
        Kind::VmHash => ValueRepr::VmHash(unsafe { take_gc::<HashData>(bits) }),
        Kind::BufStorage => ValueRepr::BufStorage(unsafe { take_gc::<BufData>(bits) }),
        Kind::HashPlain => ValueRepr::Hash(unsafe { take_gc::<HashData>(bits) }, false),
        Kind::HashItemized => ValueRepr::Hash(unsafe { take_gc::<HashData>(bits) }, true),
        Kind::SetImm => ValueRepr::Set(unsafe { take_gc::<SetData>(bits) }, false),
        Kind::SetMut => ValueRepr::Set(unsafe { take_gc::<SetData>(bits) }, true),
        Kind::BagImm => ValueRepr::Bag(unsafe { take_gc::<BagData>(bits) }, false),
        Kind::BagMut => ValueRepr::Bag(unsafe { take_gc::<BagData>(bits) }, true),
        Kind::MixImm => ValueRepr::Mix(unsafe { take_gc::<MixData>(bits) }, false),
        Kind::MixMut => ValueRepr::Mix(unsafe { take_gc::<MixData>(bits) }, true),
        Kind::Match => ValueRepr::Match(unsafe { take_gc::<MatchNode>(bits) }),
        Kind::Nil => ValueRepr::Nil,
        Kind::Whatever => ValueRepr::Whatever,
        Kind::HyperWhatever => ValueRepr::HyperWhatever,
        Kind::Bool => ValueRepr::Bool(inline_payload(bits) != 0),
        Kind::Package => ValueRepr::Package(Symbol::from_id(inline_payload(bits))),
    }
}
