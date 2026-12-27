# A `BEGIN` block can use the tokens declared before it

`my token t { a }; BEGIN { say 'a' ~~ /<t>/ }` died with "No such method 't'
for invocant of type 'Match'". A `my token`, `my rule` or `my regex` declared
above a `BEGIN` block is now found by the regexes inside that block.
