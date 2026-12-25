# An object made in a class body has all the attributes

`class C { my $one = C.new; has $.v = 5 }` made an object without `$.v`, because
the statement ran before the attribute was declared; `C.new(v => 3)` lost the
value too. The statements of a class body that make an object of the class now
run after its attributes and roles are declared, as in Rakudo.

`infix:<×=>($a, 3)`, `infix:<÷=>` and `infix:<−=>` assign to `$a`.
