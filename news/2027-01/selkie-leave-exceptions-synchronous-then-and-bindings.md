# LEAVE exceptions, `.then(:synchronous)`, and bindings without a container

The rest of what Selkie 0.99.0 showed (#26116), and two findings of the review of the previous part:

- An exception thrown by a `LEAVE`, `KEEP` or `UNDO` replaces a `return`, `next` or `last` that is
  leaving the block. It was dropped. Of a `return` or `fail` in a phaser and the exit of an inner
  block, the block's exit wins; in the body of the routine the phaser's does.
- A block in a block (`.map` in `.map`) reads the sigilless name or the imported constant that the
  outer block declares. It read the file's variable of the name.
- A `LEAVE` of a routine whose initializer threw reads the variable of its own activation, and not
  that of the activation that called it.
- A handler that runs because another handler threw writes the variables of its own frame, whatever
  readonly parameters of the same name the frames above it have.
- What a `use` in the block of a `.map` brings in ends with the block. The file read the imported
  variable after it.
- An `EVAL` after an `if` or `given` block with a `use` reads the variable of the file.
- `.then`, `.andthen` and `.orelse` take `:synchronous`.
- A `Proc::Async` write that the child does not read yet no longer holds the caller; a program that
  could not be started tells its `error-code`.
- `=:=` and `nqp::eqaddr` of two captured names that are bound to one object answer True.
- `List.from-iterator` does not read a lazy iterator ahead.
- A class derived from an `IO::Spec` class answers its methods, also through `callsame`.
- `self.Mu::clone(...)` and `self.Any::clone(...)` copy the receiver with its class.
- A coercion that fails in a `bless` a class overrides is tried once.
- `Attribute.set_value` binds an array given through a sigilless name as its own container.
- `static_id` of a method is the same in every class that composes its role; the invocant of an
  accessor has the type `A:D`; `nqp::getattr` and `nqp::bindattr` reach a Scalar's `$!value`.
