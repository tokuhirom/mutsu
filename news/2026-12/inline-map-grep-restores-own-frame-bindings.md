Inline map, grep, and first callbacks now restore only bindings owned by the
frame that consumes them. A missing temporary no longer causes a lookup
through caller frames or copies a routine's implicit `Any` topic into a real
environment binding. Topic behavior remains compatible with Rakudo, including
callbacks created in a different lexical scope.
