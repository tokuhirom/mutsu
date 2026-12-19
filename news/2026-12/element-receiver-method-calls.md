# Faster method calls on `@a.tail` and on methods returning `Map:D`

`@!stack.tail.get-bounds` — a method call on the element `.head` / `.tail`
hands back — used to rebuild its call plan on every call: the method-call
site's inline cache only took a bare instance receiver, and `.tail` returns
the element's container. The site cache now looks through an itemized or
element container to the instance it holds (the full path decontainerizes
it the same way), and puts the container back when the cache declines.

Two more pieces of the same call got cheaper:

- `.head` / `.tail` with no arguments on a plain, non-lazy Array are answered
  by the same VM lane as `.elems` / `.end`.
- A method whose return type is a builtin aggregate or code type
  (`--> Map:D`, `--> List`, `--> Callable`, ...) now runs in the lean method
  frame; its return value is still checked on the type's name.

On a model of Math::NIntegrate's `get-transform-bounds`
(`@!stack.elems ?? @!stack.tail.get-b !! %(...)` with `--> Map:D`), one call
went from 72.8k to 47.7k instructions.
