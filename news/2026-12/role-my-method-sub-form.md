### A role's methods can call its `my method` as a function

```raku
role R { my method m() { 3 }; method t { m(self) } }
class C does R { }
say C.new.t;      # 3, was "Unknown function: m"
```

This also holds for parameterized, punned and mixed-in roles. A `my sub` or
`my method` of a role is no longer visible in the methods of the class that
does the role (#23993).
