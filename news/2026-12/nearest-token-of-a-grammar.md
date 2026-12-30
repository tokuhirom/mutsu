# The nearest `token` of a grammar decides what is called

- A `token a` of a grammar, or of a role it does, replaces an inherited
  `proto token a` together with its candidates. Before, the candidates of the
  parent were tried as well. A `proto token a` likewise replaces an inherited
  plain `token a`, and a candidate `a:sym<x>` is found through a proto only.
- The `multi token`s of a parent grammar join those of the child, and the
  arguments choose among all of them.
- `token a($n is copy, $m = 7) { x { $n = 9 } }` may assign to `$n`. A default
  of a later parameter made the first one a constant in the code of the rule.
