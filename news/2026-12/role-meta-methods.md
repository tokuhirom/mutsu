# A role cannot declare a metamethod

The standard role metaobject has no `add_meta_method`. A declaration
such as `role R { method ^mm($o) { 5 } }` now fails at compile time
as in Rakudo (#25252). Class metamethods, lexical methods and custom
role declarators retain their own behavior.
