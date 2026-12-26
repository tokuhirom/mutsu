# Two `multi sub` candidates with equivalent signatures are reported

`multi f($x) { 1 }; multi f($x) { 2 }` compiled without a word, and a call then
picked one of them or died as ambiguous. The compiler now warns about each such
candidate, as rakudo does ("Potential difficulties: Redeclaration of multi sub
'f' with equivalent signatures would lead to ambiguous dispatch"). `no worries`
silences it and `use fatal` makes it an error. A type imported from a module is
not judged.
