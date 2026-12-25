# A method's write reaches the variable of its `my class` in a sub

`sub k { my class F { my $x = 10; method inc { ++$x } }; F.inc }` answered 1,
because the method captured only the variables it reads. It now answers 11.
