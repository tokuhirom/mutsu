# `import` of a class declared inside a package

`unit package P; class Note is export { multi infix:<+>(...) is export { Note.new(...) } }; import Note;`
is how Music::Helpers brings its class's operators into its own package.
mutsu imported them, but the imported operator then saw `Note` as an empty
package named `Note` and died with "No such method 'new'" (#21786). The
declaration-only pass that installs a package's routines before the unit
runs did not know about the `unit package` line, so it registered the class's
exported routines under the bare package `Note` instead of `P::Note`, and the
import picked up that copy.

That pass now qualifies an outermost class or package by the unit package.
`import Note` inside a `package P { ... }` block also failed outright ("No
exports found for module: Note"): it now resolves the bare name to the
package that holds it in the enclosing packages, as rakudo does.
