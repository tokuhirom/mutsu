# Closures of one `.map` body share a loop plan when their captures match

An inline `.map`/`.grep` loop prepares a plan for its callback: the compiled
body, the names it saves and restores, and which captured names it installs
in the consuming frame. A body that captured anything got a new plan for
every closure, so a method like
`method ev(@a) { @a.kv.map(-> $i, $p { $i + $p * $!k }).sum }` walked its
closure's capture and rebuilt that plan on every call.

What the plan reads from a capture depends only on its shape: the names of
the closure's own captured bindings and whether each is a container cell, its
tombstones, and the shared system-name layers below it. Two calls of one
method produce the same shape. Each body now keeps up to four plans keyed on
that shape (ADR-22833 Amendment 1), so later calls skip the capture walk.
Values are never part of a plan; the loop still installs each closure's own.

`MUTSU_MAP_PLAN_SHARE=off` turns the memo off. In a debug build, every reuse
also builds the plan afresh and checks that they agree.
