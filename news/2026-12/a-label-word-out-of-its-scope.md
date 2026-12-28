# A loop's label out of its scope is an undeclared name

`{ L: for 1 { } }; say L` and `say L; L: for 1 { }` are refused with
"Undeclared routine: L". They printed the word `L`.
