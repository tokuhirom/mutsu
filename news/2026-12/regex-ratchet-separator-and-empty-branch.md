# Regex: `%%` under `:ratchet`, `:i` in a separator, and `:r || b`

- `:i` and `:m` now reach the separator of `%` and `%%`: `"1a1" ~~ /:i 1+ % A/` matches all of it.
- `%%` gives back what it took even under `:ratchet`, as in Rakudo: `token { 1+ %% ',' ',1' }` matches `1,1`. A written `:` still commits.
- A modifier or a declaration in front of an operator is an empty first branch: `/:r || b/` matches the empty string. `m:r/|| b/` and `token { || b }` do not change.
- `m:ex/:r …/` and `.match(token { … }, :ex)` find one match.
- Captures under `&` and `&&` are numbered once per group in a repetition, and are empty lists where the branch was not taken.
- `<?before <[\w] - [b]> || b>` compiles.

(#24939)
