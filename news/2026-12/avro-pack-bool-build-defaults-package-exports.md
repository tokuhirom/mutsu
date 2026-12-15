# Four fixes found through Avro

- `pack("C", True)` packs byte 1. A `Bool` numified to 0 there.
- A subclass `submethod BUILD` sees its parents' attribute defaults
  (`has $.a = 5`, a role's `has $.aliases = ()`). Each class's defaults now
  apply right after that class's own BUILD, as rakudo's BUILDALL does.
- Classes in one `package` block that each declare `constant type` each read
  their own value. From the second class on they had read the last class's.
- A module file without `unit` that exports a class or role from a package
  block (`package Avro { class BlobStream is export }`) gives the importer
  that type, not `Any` (#22294).
