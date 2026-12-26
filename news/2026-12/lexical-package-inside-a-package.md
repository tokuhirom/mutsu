# `In::f()` reaches a `my class In` of the same class

A method that called an `our sub` of a `my class In` or `my module In` declared
in its own class, or a sub of a `my module` that did, died with "Could not find
symbol '&f' in 'GLOBAL::In'", and `$In::v` read `Any`. Both now find the
package that the body declares.
