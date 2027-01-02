# Pushing into what an accessor returned is faster in methods

`$node.children.push: ($k => $v)` holds what `$node.children` returned while the argument is
computed. A method body that does so, or that asks `@list.all ~~ Str` and also creates an
object, now stays in its compiled form to the end. `ML::TriesWithFrequencies` builds and
merges its tries with both.
