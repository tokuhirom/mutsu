//! What each `EXPORT::<tag>` stash of a module holds under one name.
//!
//! ```raku
//! my package EXPORT::extended { our &f = &long }
//! my package EXPORT::DEFAULT  { our &f = &short }
//! ```
//!
//! The other export tables have one value per name of a module, and the tags
//! it is exported under. Where two stashes of a module bind one name to
//! different things, the import reads the requested tag's here (#23925).

use super::*;

/// What the stashes of a module hold under one name, by tag.
pub(crate) type TagValues = Vec<(String, Value)>;

impl Interpreter {
    /// Record that the `tag` stash of `module` holds `value` as `name` (a
    /// scalar without its sigil).
    // Cost: O(t), t = tags `name` is exported under.
    pub(crate) fn record_export_tag_value(
        &mut self,
        module: &str,
        name: &str,
        tag: &str,
        value: &Value,
    ) {
        let mut table = self.module.world.export_tag_values.write_guard();
        let entries = crate::runtime::cow_table_mut(&mut table)
            .entry(module.to_string())
            .or_default()
            .entry(name.to_string())
            .or_default();
        match entries.iter_mut().find(|(known, _)| known == tag) {
            Some(entry) => entry.1 = value.clone(),
            None => entries.push((tag.to_string(), value.clone())),
        }
    }

    /// The tag whose stash an import of `name` under `tags` reads, when the
    /// stashes of `module` differ on it: the last requested one that has the
    /// name. `None` leaves the name to the tables that hold one value.
    // Cost: O(t * r), t = tags `name` is exported under, r = requested tags.
    fn selected_export_tag(&self, module: &str, name: &str, tags: &[String]) -> Option<String> {
        let table = self.module.world.export_tag_values.read();
        let entries = table.get(module)?.get(name)?;
        if entries.len() < 2 {
            return None;
        }
        let has = |tag: &str| entries.iter().any(|(known, _)| known == tag);
        let requested = if tags.is_empty() {
            has("DEFAULT").then_some("DEFAULT")
        } else {
            tags.iter().rev().map(String::as_str).find(|tag| has(tag))
        };
        requested
            .or_else(|| has("MANDATORY").then_some("MANDATORY"))
            .map(str::to_string)
    }

    // Cost: O(t), t = tags `name` is exported under.
    fn export_tag_value(&self, module: &str, name: &str, tag: &str) -> Option<Value> {
        let table = self.module.world.export_tag_values.read();
        let entries = table.get(module)?.get(name)?;
        let (_, value) = entries.iter().find(|(known, _)| known == tag)?;
        Some(value.clone())
    }

    /// The value an import of `name` from `module` under `tags` binds.
    // Cost: as `selected_export_tag`, plus one export value lookup.
    pub(super) fn imported_var_value(
        &self,
        module: &str,
        name: &str,
        tags: &[String],
    ) -> Option<Value> {
        self.selected_export_tag(module, name, tags)
            .and_then(|tag| self.export_tag_value(module, name, &tag))
            .or_else(|| self.exported_var_value(module, name))
    }

    /// Whether an import of the routine `name` under `tags` takes one stash's
    /// own routine, not the module's one routine of the name.
    // Cost: as `selected_export_tag`.
    pub(super) fn import_selects_tag_routine(
        &self,
        module: &str,
        name: &str,
        tags: &[String],
    ) -> bool {
        self.selected_export_tag(module, &format!("&{name}"), tags)
            .is_some()
    }

    /// The running import leaves `name` to its block, which reads it with
    /// `OpCode::GetImportedVar` right after: keep which stash it selected.
    // Cost: as `selected_export_tag`.
    pub(super) fn note_block_import_tag(&mut self, module: &str, name: &str, tags: &[String]) {
        let key = (module.to_string(), name.to_string());
        match self.selected_export_tag(module, name, tags) {
            Some(tag) => {
                self.module.block_import_tags.insert(key, tag);
            }
            None => {
                self.module.block_import_tags.remove(&key);
            }
        }
    }

    /// The value the last import of `name` from `module` selected for its
    /// block.
    // Cost: O(t), t = tags `name` is exported under, plus one lookup.
    pub(crate) fn block_imported_var_value(&self, module: &str, name: &str) -> Option<Value> {
        self.module
            .block_import_tags
            .get(&(module.to_string(), name.to_string()))
            .and_then(|tag| self.export_tag_value(module, name, tag))
            .or_else(|| self.exported_var_value(module, name))
    }
}
