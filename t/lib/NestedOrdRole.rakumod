# Fixture for t/oo/attribute/nested-class-attribute-trait-runs-once.t (#21944):
# a role whose body exports an attribute trait, both logging when they run.
PROCESS::<@NESTED-ORD-LOG> = [];

role NestedOrdRole {
    @*NESTED-ORD-LOG.push: "body for {$?CLASS.^name}";
    multi sub trait_mod:<is>(Attribute $a, :$nested-ord!) is export {
        @*NESTED-ORD-LOG.push: "trait $nested-ord";
    }
}
