# Two modules' multi families of one name stay apart

When a program imported a `multi` family from one module, a routine of another
module that called its own family of the same name was answered by the imported
one, or failed as ambiguous. Each module now calls its own candidates (#23082). A
module that exports only the `proto` of a family also sees the candidates the
importing script adds to it, as in rakudo (#23071).
