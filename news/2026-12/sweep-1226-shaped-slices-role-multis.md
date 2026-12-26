# Shaped-array slices of one index, and multis over types of a role body

Three distributions that the ecosystem sweep found failing pass again.

- A list of one index into a one-dimensional shaped array is a slice:
  `@b[@i] = (5,)` stores `5`, and so does each target of
  `(@b[$i++], @b[$i++]) = (1, 2)`. The value used to be stored as a list
  (Net::IP::Parse).
- A `multi sub` in a role body ranks its candidates by the roles that body
  declares. They counted as unrelated to every argument, so a wider candidate
  could win and call itself for ever (XML::Class, Audio::Hydrogen).
- `.candidates` of a built-in multi method with one candidate, such as
  `Mu.Numeric`, lists that candidate with its file and line, not the proto
  (sourcery).
