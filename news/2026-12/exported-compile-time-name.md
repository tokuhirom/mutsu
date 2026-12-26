# A module may export `$?NAME` again

`sub EXPORT { Map.new: '$?NAME' => … }` gives the unit that uses the module a
variable with a `?` twigil. 2.1.0's check for unknown compiler variables refused
it with "Variable '$?NAME' is not declared". `UNICODE-VERSION` works again.
