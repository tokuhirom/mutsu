# `.WHY` of a multi candidate in a sibling block

Two blocks that each declare their own `multi my-main` family filed the
first block's `#|` comment and the second block's under keys that collided:
the parser numbers candidates across the whole unit, while each family
numbers its own from 0. `&my-main.candidates[0].WHY` in the second block
answered the first block's comment.

A routine's declarator comment now records the line its declaration starts
on. When one name is documented more than once in the running unit, `.WHY`
on a sub or candidate takes the comment on its own declaration's line.
CommandLine::Usage's `t/10-parse.t` relies on this.
