# `self.VAR` is the invocant

Inside a method, `self.VAR` answered a `Scalar`, as if `self` were a
variable. In Rakudo `self` is the bare invocant, so `self.VAR` is the object
itself (`self.VAR === self`), also inside a closure or a `.map` block. A
variable that holds `self` (`my $s = self`) keeps its own `Scalar` (#22843).
