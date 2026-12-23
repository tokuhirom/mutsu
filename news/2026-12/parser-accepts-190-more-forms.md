# The parser accepts 190 more forms that rakudo does

A report on `mutsu-syntax` (#23182) listed 250 lines that `raku -c` accepts and
mutsu refused, never finished or panicked on. About 190 of them parse now:

- grouped and `&`-sigiled attributes, `handles` lists, assignment
  metaoperators on lists, list infixes after `?? !!`, and trailing commas
- quotes: blanks before a delimiter, escaped delimiters, more `$` forms in
  interpolation, and heredoc delimiters in `<< >>` and `[[ ]]`
- phasers, `react` and `qx` as the operand of an infix, and a second statement
  modifier after a phaser

Two of them were silent wrong answers rather than errors: `[[+] 1, 2]` was `[0]`
and is now `[3]`, and `qx{a} + 1` was read as two statements.

An unclosed quote inside `qww< >` or `« »` is reported instead of hanging the
parser.

Running those forms showed wrong results in code that already parsed:

- `($a, $b) = 5` stored a `Failure` in `$b`. A source that does not iterate is a
  list of itself, a hash is the list of its pairs, and a user `Iterable` is
  iterated.
- `($a, $b) minmax 1` built a Range that followed later changes of `$a`.
- `($a, $b) Z= 1, 2` stored nested lists.
- `($a, $b) += 1`, `($c := $d) = 2`, `$b R(+)= $d` and `[!(<)] 1, 2` died.
