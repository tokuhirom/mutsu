# A redefined core operator is called at its own level, and only for its own spelling

A program may declare a routine for a core operator. Several of them were
ignored, read at the wrong precedence, or called where Rakudo runs the core
operator (#23998):

- `=>`, `xx` and a lexical `my &infix:<,>` now call the declared routine:
  `sub infix:<xx>($a, $b) { "in" }; $x xx 2` is `in`. `xx` hands over its left
  side unevaluated, so `$n++ xx 3` still counts. The words of `<a b c>` are no
  comma list.
- `andthen`, `orelse` and `notandthen` with a declared `multi` try its
  candidates and run the core operator when none accepts the operands.
- `1, 2 andthen 3, 4` and `1, 2 ... 3, 4` give a declared operator the whole
  lists, and `1 ~ 2 ∘ 3 ~ 4` reads `∘` at the level of `~`.
- An operator declared `is tighter(&infix:<or>)` or `is equiv(&infix:<and>)`
  sits at that level: `say 1 aa 2` is `(say 1) aa 2`.
- `∈` and `(elem)`, `⊂` and `(<)`, `≤` and `<=`, `≠` and `!=` are routines of
  their own: a declaration of one leaves the other alone.
- `sub infix:<~~>`, `infix:<=>` and `infix:<:=>` are refused with
  `X::Syntax::Extension::SpecialForm`: the compiler reads them itself.

Also without any declaration, a statement modifier in `[ ]` takes the whole
list before it: `[1, 2 for ^2]` is `[(1, 2), (1, 2)]`; it was `[1, (2, 2)]`.

A hyper or a reduction over a routine variable (`@a >>[&f]>> @b`, `[[&f]] @a`)
finds a `sub f` declared in an inner block.
