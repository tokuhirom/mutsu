# A module's export scan no longer moves the importer into the module

The parser scans a `use`d module's source for the names it exports. The scan saved and restored the
importer's scopes and package path, but not its `unit` package. Scanning a `unit module X;` left `X`
as the importer's unit package, so the importer's later statements were parsed as standing in `X`.
A top-level `BEGIN` after such a `use` then did not run at parse time, and a later `use` did not
import at parse time.

The scan result is cached, so this happened only on a cold cache: the first run of a program
differed from the second. The scan now restores the importer's unit package too.
