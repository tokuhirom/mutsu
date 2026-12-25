# Regexes say what is wrong with them

- Regexes say what is wrong with them as rakudo does (#24201): `/a,b/`,
  `/a=b/`, `/{ 1 + }/`, `/<[a-b]>/`, `tr/a-b/x/` and `/a{2}/` are refused with
  rakudo's words, and `/a b/` warns that the space is not significant.
- A rule that does not exist (`/<nosuch>/`) dies in `so`, `if`, `.comb`,
  `.split`, `.grep`, `s///`, `where` and the other places that match a regex,
  where it used to count as "no match".
- `/<?&foo>/`, `/<!$r>/`, `/<?::("name")>/` and `"$¢"` work, and an `EVAL` sees
  the lexical regexes around it as `&foo` and `<&foo>`.
- A heredoc removes its indentation by columns, so tabs count as `.indent`
  counts them, and warns about a line that has less of it.
- `also does Positional` in a class body composes the built-in role.
