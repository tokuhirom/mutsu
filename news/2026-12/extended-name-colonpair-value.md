# Extended names take a parenthesized or bare colon-pair value

A routine or rule declaration name may end in a colon pair whose value is
parenthesized. With `constant NAWS = "naws"`, `token data:sym(NAWS)` is the
rule `data:sym<naws>`, and `method w:a(1 + 2)` is the method `w:a<3>`. As in
rakudo, the value is evaluated at compile time and spelled by its `Str`. The
parser reads a literal, a string constant, or an expression the program's
parse-time run takes. A grammar's proto token then dispatches to the
candidate, and the action method of the same name runs.

An operator-category base now takes a bare adverb in a declaration too.
`method term:none ($/)` is the plain extended name `term:none`, which declares
no operator. That was the parse error blocking Alma's `Alma::Parser::Actions`
(#20665).

A value the parser cannot know yet, such as an enum value imported into a
module (Net::Telnet's `:sym(NAWS)`), is #20670. Referring to an extended name at
a call site (`&foo:bar<x>`) is #20671.
