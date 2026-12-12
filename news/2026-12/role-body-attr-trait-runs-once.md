# A custom attribute trait runs once when the class composes a role with a body

mutsu composes a class's header roles before the class body runs. For a role
with a body it used to publish the class's attributes as stand-ins and run
their custom traits on them first, so that a role body introspecting the class
sees the traits' effect. The real class body then ran the same traits again.
User trait code ran twice, and the first run's arguments named class-body
declarations not reached yet: Algorithm::Genetic's `is mutable(&mutate-int)`
died with "Mutable trait requires a Callable argument, received: 'Nil'". The
stand-in pass now runs only for a role body that names the class
(`$?CLASS`/`::?CLASS`), the only kind of body that can observe it (#21473).
