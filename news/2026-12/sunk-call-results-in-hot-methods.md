# An unsuccessful `run` whose result a method drops throws every time

A statement call that answers an unsuccessful `Proc` (`self.build;` where `method build { run('make') }`) throws
`X::Proc::Unsuccessful`. After about 200 calls of the method that holds the statement it stopped throwing, and the method
went on as if the command had succeeded. The same happened to an unhandled object of a `Failure` subclass. 2.1.0 has this
bug, 2.0.0 does not.

Methods that drop what a call answers from its own parameter (`self.add($x); self.add($y); self`) also stay in their
compiled body now.
