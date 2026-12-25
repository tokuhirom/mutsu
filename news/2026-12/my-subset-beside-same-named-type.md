# A module's `my subset` keeps apart from types of the same name

`my subset E` in a module was mixed up with a class `E` elsewhere in the
program, or with another module's `my subset E`: a variable, an array element
type, a parameter or `Array[E]` checked the wrong type. Each name now stands
for the declaration its own scope sees (#24352).
