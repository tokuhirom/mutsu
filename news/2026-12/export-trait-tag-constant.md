# `is export(...)` reads tags from a colon-pair constant

An `is export(...)` trait may name a constant instead of spelling its tags.
FindBin, for example, declares `constant OPTION-TAGS = |( :resolve, :verbose )`
and then writes `is export( :Bin, :DEFAULT, OPTION-TAGS )`. rakudo applies the
trait at compile time and reads the constant's pair keys as tags. mutsu
reported every bare word in the trait as "Undeclared routine", so FindBin,
FindBin::libs and ProcStats could not load (REA cluster c0f537f8). The parser
now records a constant whose value is a list of colon pairs, and the trait
reads its keys. An undeclared name is still an error.
