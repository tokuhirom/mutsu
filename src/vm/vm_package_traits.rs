//! Package type traits use the same compiled multi-dispatch as class traits.

use super::*;

impl Interpreter {
    /// A constant passes its initializer value and the symbol spelling to
    /// the multi. A miss is an ordinary dispatch failure (#23411).
    // Cost: O(n + c), n = trait name bytes, c = candidates, plus the handler.
    pub(super) fn exec_apply_constant_trait_op(
        &mut self,
        code: &CompiledCode,
        symbol_idx: u32,
        trait_idx: u32,
    ) -> Result<(), RuntimeError> {
        let argument = self
            .stack
            .pop()
            .ok_or_else(|| RuntimeError::new("Missing trait argument"))?;
        let value = self
            .stack
            .last()
            .cloned()
            .ok_or_else(|| RuntimeError::new("Missing constant value"))?;
        let key = crate::vm::vm_value_helpers::const_str(code, trait_idx);
        let args = vec![
            value,
            Value::pair(key.to_string(), argument),
            Value::pair(
                "SYMBOL".to_string(),
                code.constants[symbol_idx as usize].clone(),
            ),
        ];
        let mut error = match self.vm_call_trait_mod_is(args.clone()) {
            Ok(_) => return Ok(()),
            Err(error) if Self::is_trait_mod_no_candidate(&error) => {
                self.multi_no_match_error("trait_mod:<is>", &args)
            }
            Err(error) => error,
        };
        if error.control.is_none() {
            let exception = error.exception_value_with_backtrace(|| None);
            if let Some(message) = self.exception_message_text(&exception) {
                error.message = message.into();
            }
            error.exception = Some(Box::new(exception));
            error.set_code(Some(crate::value::RuntimeErrorCode::ParseGeneric));
            error
                .cold
                .get_or_insert_with(Default::default)
                .declaration_error = true;
        }
        Err(error)
    }

    /// `OpCode::ClaimTypeTraits`.
    // Cost: O(1), plus one name lookup of the handler in a shell.
    pub(super) fn exec_claim_type_traits_op(
        &mut self,
        code: &CompiledCode,
        site_idx: u32,
        shell: bool,
    ) {
        let decl_id = code.constants[site_idx as usize].as_int().unwrap_or(0) as u64;
        let left_to_declaration =
            shell && !self.has_registry_or_lexical_trait_mod("trait_mod:<is>");
        let mut registry = self.types.registry_mut();
        let run = !left_to_declaration && registry.nested_shell_traits_applied.insert(decl_id);
        drop(registry);
        self.stack.push(Value::truth(run));
    }

    // Cost: O(a + c), a = trait name bytes, c = trait_mod:<is> candidates; excludes the callback body.
    pub(super) fn exec_apply_package_trait_op(
        &mut self,
        code: &CompiledCode,
        package_idx: Option<u32>,
        trait_idx: u32,
        explicit_argument: bool,
    ) -> Result<(), RuntimeError> {
        let argument = self.stack.pop().unwrap_or(Value::TRUE);
        let package = match package_idx {
            Some(package_idx) => code.const_sym(package_idx),
            None => match self.stack.last().map(Value::view) {
                Some(ValueView::Package(registered)) => registered,
                _ => return Err(RuntimeError::new("Subset trait requires a registered type")),
            },
        };
        let name = crate::vm::vm_value_helpers::const_str(code, trait_idx);
        if crate::ast::will_complain::is_entry(name) {
            self.declare_type_complaint(package, argument);
            return Ok(());
        }
        if name == crate::runtime::implementation_detail_types::TRAIT_NAME {
            self.types
                .set_implementation_detail(package.as_str(), argument.truthy());
            return Ok(());
        }
        let known_type = self.has_type(name)
            || self.types.has_class(name)
            || self.types.has_role(name)
            || Self::is_builtin_type(name)
            || crate::core_type_names::contains(name);
        let target = Value::package(package);
        let trait_argument = if known_type && !explicit_argument {
            Value::package(Symbol::intern(&self.canonical_class_parent_name(name)))
        } else {
            Value::pair(name.to_string(), argument)
        };
        if self.has_registry_or_lexical_trait_mod("trait_mod:<is>") {
            match self.call_trait_mod_lexical_first("trait_mod:<is>", vec![target, trait_argument])
            {
                Ok(_) => return Ok(()),
                Err(error) if Self::is_trait_mod_no_candidate(&error) => {}
                Err(error) => return Err(error),
            }
        }
        let is_enum = (self.types.registry().enum_types).contains_key(package.as_str());
        if is_enum && name == "rw" {
            return Ok(());
        }
        if known_type && is_enum {
            return Err(RuntimeError::new(format!(
                "Base type has already been set for {package}"
            )));
        }
        if name == "DEPRECATED" {
            return Ok(());
        }
        // A subset or an enum comes on the stack; a package of its name may
        // have been declared before.
        let package_kind = package_idx.and_then(|_| {
            self.types
                .registry()
                .package_kinds
                .get(package.as_str())
                .copied()
        });
        if name == "repr"
            && let Some(kind) = package_kind
        {
            let kind = match kind {
                crate::ast::PackageKind::Module => "module",
                _ => "package",
            };
            return Err(RuntimeError::new(format!(
                "'{kind}' does not support custom representations"
            )));
        }
        let method = match name {
            "rw" => Some("set_rw"),
            "hidden" => Some("set_hidden"),
            "ctype" => Some("set_ctype"),
            "nativesize" => Some("set_nativesize"),
            "unsigned" => Some("set_unsigned"),
            _ if known_type => Some("add_parent"),
            _ => None,
        };
        if let Some(method) = method {
            let how = match package_kind {
                Some(crate::ast::PackageKind::Module) => "Metamodel::ModuleHOW",
                _ if self
                    .types
                    .registry()
                    .enum_types
                    .contains_key(package.as_str()) =>
                {
                    "Metamodel::EnumHOW"
                }
                _ if self.types.registry().subsets.contains_key(package.as_str()) => {
                    "Metamodel::SubsetHOW"
                }
                _ => "Metamodel::PackageHOW",
            };
            return Err(RuntimeError::meta_method_not_found(method, how));
        }
        Err(self.types.unknown_parent_error(package.as_str(), name))
    }
}
