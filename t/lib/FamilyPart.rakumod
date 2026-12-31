unit module FamilyPart;

# A family that calls itself; FamilyExtended adds a candidate to it.
multi part(Str $n) { "s" }
multi part(@n) is export { my $r = ''; for @n { $r ~= part($_) }; "a$r" }

multi named-part(Str $n, :$x!) { "s$x" }
multi named-part(@n, :$x!) is export { my $r = ''; for @n { $r ~= named-part($_, :$x) }; "a$r" }

proto down(|) is export {*}
multi down(Int $n) is export { $n ?? "i" ~ samewith($n - 1) !! "z" }
multi down(@n) is export { "a" ~ down(@n[0]) }
