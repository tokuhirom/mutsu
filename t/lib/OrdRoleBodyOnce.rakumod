# Fixture for t/modules/import-export/role-body-once-with-export-check-code.t
# (#21526): a role whose body has a statement and exports an attribute trait.
# Both write to `@*ORD-LOG`, which loading the module creates.
PROCESS::<@ORD-LOG> = [];
role OrdRoleBodyOnce {
    @*ORD-LOG.push: "body for {$?CLASS.^name}";
    multi sub trait_mod:<is>(Attribute $a, :$ord!) is export { @*ORD-LOG.push: "trait $ord" }
}
