# `samewith` without parentheses calls the routine again

`samewith` as a bare word was the string `"samewith"`; it is a call without
arguments, like `callsame` and `nextsame`:

```raku
multi f()   { 1 }
multi f($a) { samewith }
say f(3);    # 1
```

Also:

- `lastcall` and `nextcallee` in a plain sub, where no dispatcher runs, throw
  `X::NoDispatcher`; they answered `False` and `Nil`.
- `sprintf(|())` and `printf(|())` throw "Too few positionals passed". The first
  answered an empty string, the second died of an internal error.
