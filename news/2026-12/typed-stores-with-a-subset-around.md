# Typed assignments stay fast in a program that declares a `subset`

An assignment to a variable or attribute of a core type (`my int $pos`,
`my Str $s`, `has Int $.n`) took a much longer path as soon as the program, or
any module it loads, declared a `subset`, whatever its name. Now only a subset
named like a core type (`subset int of ...`) does that. The first
`$!text ~= "..."` on an attribute with no value yet is shorter too. Reading a
CSV file with Text::CSV gains the most (Refs #21074).
