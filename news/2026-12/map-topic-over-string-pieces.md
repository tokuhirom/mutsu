# Writing to the topic over a string's pieces is refused

`"a b".words.map({ $_ ~= "x" })` dies with "Cannot assign to an immutable value", as in Rakudo. The same holds for `.comb`, `.split`, `.lines`, for what `xx` repeats (`($x xx 2).map({ $_++ })`), and for `.grep` and `.first` over them. Copy the value first (`-> $w is copy { … }`), or map over an `Array`.
