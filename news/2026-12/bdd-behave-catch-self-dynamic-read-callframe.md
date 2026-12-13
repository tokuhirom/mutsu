# CATCH `self` in a method's `my sub`, fatal missing dynamics in `try`, method frames in `callframe`

Three fixes found through BDD::Behave's new tests:

- In a CATCH inside a `my sub` declared in a method, `self` answered the invocant of the method
  that threw. It is now the enclosing method's invocant.
- Reading an undeclared dynamic variable inside `try` now throws X::Dynamic::NotFound, because
  `try` is `use fatal` for its scope. It used to stay a soft Failure.
- `callframe(2)` from a sub called in a method now reaches the method's call site. It used to
  run past the stack into the setting frame (line 1).
