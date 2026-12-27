# Named `:@x`, `:%x` and `:&x` parameters no longer slow a call down

A sub or method with a plain `:@x`, `:%x` or `:&x` parameter, required or
optional, with a default or without, no longer sends its calls to the general
argument binder.
