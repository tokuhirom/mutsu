# A slang's `proto` declarator keeps what its action did at parse time

Since ADR-19903, a slang's `routine-declarator` action runs at parse time and works
on a stand-in for the routine it declares. The class then installs that same
object, so a role the action mixes in (`$method.meta-object does Tagged`) stays on
the method. Three gaps broke EEL's `proto pattern item {*}` / `pattern item:sym<a>`
families, whose files died with "Unknown compiled subpattern 'item'":

- A `proto` method did not adopt its stand-in; only a plain method did. Its role
  was lost, and `.^find_method('item')` answered a bare `Method`.
- The stand-in answered `.name` with an empty string. EEL reads the name at parse
  time to tell which proto a `:sym<…>` candidate belongs to, so no family was
  found. It now answers the declared name (`item`, `item:sym<a>`), as rakudo's
  meta-object does.
- A `proto`'s stand-in answered `is_dispatcher` False, so EEL's "A proto pattern
  must have a {*} body" check never fired. It now answers True. A stand-in for a
  `{*}` body also lowers now instead of failing.
