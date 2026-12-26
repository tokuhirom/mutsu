# Methods of objects whose class derives from a built-in type

- The text methods of an `is Str` object (`.uc`, `.substr`, `.trim`, `.words`, `.split` and so on, and `uc $obj`) answer objects of its class. They read the text the object holds, also when the class declares its own `Str`.
- `.list`, `.head`, `.unique`, `.pick` and the other list methods of an `is Int` or `is Str` object hand on the object itself.
- `.classify-list` and `.categorize-list` of an `is Hash` object fill and answer that object.
- `callsame` in the `new` of an `is Match` or `is Failure` class builds the object.
- `Proc.new` without a run has the exit code 1 and an empty `Array` as its `.command`; an object of an `is Proc` class that ran nothing is false.
- `.raku` and `.gist` of an `is Capture` object show its parts.
