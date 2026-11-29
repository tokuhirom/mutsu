# The construction kernel serves classes with smileys and composed roles

The construction kernel (ADR-19399) refused two common class shapes outright:
a class with a definedness smiley on an attribute (`has Str:D $.value is
required`), and a class composing a role the program declared. YAMLish's
`Quoted` is both (`class Quoted does Single`, where `Single` declares two
`Str:D ... is required` attributes), so every `Quoted.new(...)` took the general
constructor.

The kernel now reads the class's smiley rules when it builds a plan for a key
set. A provided `$` attribute checks definedness per call: a type object for
`:D`, or a defined value for `:U`, declines to the general constructor, which
raises the usual error. An unprovided attribute's seed must already satisfy
its smiley, or the plan is refused. A smiley on an `@`/`%` attribute
constrains its elements, so it stays with the general constructor. The class
check also admits user-declared roles in the MRO, since they carry no builtin
payload either.

callgrind, profiling build, per call: `Quoted.new(:value("v$_"), :$tag,
:$anchor, :type("'"))` (the #19384 reproducer) 24.5k → 18.0k instructions
(−26.6%).
