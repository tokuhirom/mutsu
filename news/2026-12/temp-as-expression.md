# `temp` and `let` over elements and attributes answer what they assign

`say (temp %h<a> = 3)` and `say (temp $o.a = 3)` print 3; they answered the
whole hash and `Nil`. `temp @a[$i++] = 9` evaluates its subscript once: it used
to save one element and write to another, which then kept the new value. `temp`
over a read-only attribute is refused with `X::Localizer::NoContainer`.
