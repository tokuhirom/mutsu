//! The variables a block captures that `vm_spec_map_decl` runs in place of the
//! frame: where the running body holds each, and their values for one run.

use super::vm_method_frame_plan::{LocalInit, MethodFramePlan};
use super::vm_spec_body::MAX_SPEC_LOCALS;
use super::vm_spec_body_shape::local_index;
use super::vm_spec_exec::SpecRun;
use super::vm_spec_run::SpecStores;
use super::*;
use crate::opcode::attr_capture_code::is_private_attr_local;

/// Where the running body holds a variable the block captures.
#[derive(Debug, Clone, Copy)]
pub(super) enum MapCapture {
    /// The body's own `my`.
    Local(u8),
    /// The body's positional argument.
    Arg(u16),
    /// The body's named parameter.
    Named(u16),
    /// A private attribute of the receiver.
    Attr {
        /// The storage keys it may have, in the order the frame tries them.
        keys: [Symbol; 2],
        bare: Symbol,
        /// The body's own slot of the attribute, under which it buffers a
        /// store.
        slot: Option<u32>,
    },
}

/// What the running body's variables are: its frame plan, the invocant's place
/// among the parameters, whether it is a method's body and has attributes, and
/// its declaration.
pub(super) type CapturedFrom<'a> = (
    &'a MethodFramePlan,
    usize,
    bool,
    &'a crate::runtime::MethodDef,
);

/// Where the running body holds the variables `cc` captures.
// Cost: O(u * k), u = its captures, k = the body's variables.
pub(super) fn map_captures(
    (body, cc): (&CompiledCode, &CompiledCode),
    declared: &[u32],
    (plan, inv_offset, receiver, def): CapturedFrom<'_>,
) -> Option<Box<[MapCapture]>> {
    (0..cc.upvalue_syms.len())
        .map(|i| {
            let Some(slot) = *cc.upvalue_parent_slots.get(i)? else {
                let name = cc.upvalue_syms.get(i)?.as_str();
                return (receiver && is_private_attr_local(name))
                    .then(|| attribute(body, plan, name))
                    .flatten();
            };
            if let Some(k) = local_index(declared, slot) {
                return Some(MapCapture::Local(k));
            }
            match plan.locals.get(slot as usize)? {
                LocalInit::Param(p) if def.param_defs.get(*p as usize)?.named => {
                    super::vm_spec_exec_named::spec_named_param_ok(def, *p as usize)
                        .then(|| u16::try_from(*p).ok().map(MapCapture::Named))
                        .flatten()
                }
                LocalInit::Param(p) => (*p as usize)
                    .checked_sub(inv_offset)
                    .and_then(|p| u16::try_from(p).ok())
                    .map(MapCapture::Arg),
                _ => None,
            }
        })
        .collect()
}

/// The private attribute whose local is `name`.
// Cost: O(k), k = the body's locals.
fn attribute(body: &CompiledCode, plan: &MethodFramePlan, name: &str) -> Option<MapCapture> {
    let (keys, bare) = match plan.attribute_init(name) {
        LocalInit::AttrPrivate { qualified, bare } => ([qualified, bare], bare),
        // One stored under another key shares its bare name, which
        // `site_cacheable_slot` refuses.
        LocalInit::AttrAggregate { bare, .. } => ([bare, bare], bare),
        _ => return None,
    };
    let slot = body.locals.iter().position(|local| local == name);
    Some(MapCapture::Attr {
        keys,
        bare,
        slot: slot.and_then(|slot| u32::try_from(slot).ok()),
    })
}

impl MapCapture {
    /// The variable's value now. `None` for one whose read may run code.
    // Cost: O(p), p = the arguments.
    pub(super) fn value(
        self,
        vm: &mut Interpreter,
        (run, stores, locals): (&SpecRun<'_>, &SpecStores, &[Value; MAX_SPEC_LOCALS]),
    ) -> Option<Value> {
        let plain = |v: &Value| {
            v.is_inert_scalar_store_payload() || v.as_array().is_some() || v.as_hash().is_some()
        };
        match self {
            MapCapture::Local(k) => locals.get(usize::from(k)).cloned(),
            MapCapture::Arg(p) => {
                let args = run.args.get(..=usize::from(p))?;
                let arg = args.last()?;
                (!args.iter().any(Value::is_string_pair_value) && plain(arg)).then(|| arg.clone())
            }
            MapCapture::Named(p) => vm.spec_named_param(run, usize::from(p)).filter(plain),
            MapCapture::Attr { keys, bare, slot } => {
                if let Some(stored) = slot.and_then(|slot| stores.get(slot)) {
                    return plain(stored).then(|| stored.clone());
                }
                let ValueView::Instance { attributes, .. } = run.receiver.view() else {
                    return None;
                };
                let held = attributes.peek(|map| {
                    if map.has_undeclared() {
                        return None;
                    }
                    let layout = map.layout()?;
                    let key = keys.into_iter().find(|key| map.get(*key).is_some())?;
                    let slot = layout.site_cacheable_slot(key, bare, true)?;
                    Some(map.slot_vivify(slot)?.deref_container())
                })?;
                plain(&held).then_some(held)
            }
        }
    }
}
