Multi dispatch now treats a method's `self` argument as a readonly frame invocant. An `is rw` candidate no longer takes precedence over its readonly sibling when passed `self`.
