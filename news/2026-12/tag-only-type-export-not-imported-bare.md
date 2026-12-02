# A tag-only exported type is no longer imported by a plain `use`

A module's exported types reach the importer by their bare name through an
alias the import installs. That alias used to be copied for every exported
type when the module loaded, whatever its export tags and whatever kind of
import loaded it. So `use M` made a `class Tagged is export(:extra)`
reachable as `Tagged`, and `need M` made every exported type reachable bare,
where rakudo reports `Undeclared name` (or `Invalid typename` in a
parameter).

The bare-name alias is now an import like any other (#19906): each `use`
copies the aliases of the types its tags select (`DEFAULT` with no tags,
`MANDATORY` always, everything under `:ALL`) from the module's own alias
table into the importing package, on the first load and on every re-`use` of
an already-loaded module alike, and `need` copies none. The qualified name
(`M::Tagged`) still resolves either way.
