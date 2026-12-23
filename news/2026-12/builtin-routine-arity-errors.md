# A built-in routine called with the wrong number of arguments says so

`chars 1, 2` died with "Unknown function: chars", as if the routine did not
exist. It is now refused at compile time, as in Rakudo ("Calling chars(Int, Int)
will never work with signature of the proto ($, *%)"), when the types of the
arguments are known, and otherwise dies with "Too many positionals passed;
expected 1 argument but got 2".
