# A declared regex called by its name is called with a cursor

- `my regex r { x }; r("a")`, `"a".&r` and `(1, 2).map(&r)` die as in rakudo
  ("Did you try to call a token / rule / regex directly?"). They answered the
  `Regex` itself. `r($match)` matches at the position of the match.
- `G.t` and `G.new.t(5)` for a `token t` of a grammar name the missing instance
  or the wrong number of arguments.
