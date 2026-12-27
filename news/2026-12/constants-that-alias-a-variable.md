# A constant aliases the variable it is initialized with

`constant C = my $x = 5` binds `C` to `$x`, as in Rakudo: `C` follows a later
`$x = 7`, and `C = 9` or `C++` goes to `$x`. An anonymous variable
(`constant $c = $ = 5`, `constant %cache = my %`) works the same way, in a
class, a module and a routine, where it is made once and keeps its value from
call to call. `constant @c = @x` and `constant %h = %x` are the array and the
hash themselves instead of a copy. A constant initialized with a value still
refuses an assignment.
