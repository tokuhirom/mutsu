use Test;

# The object a declaration answers is immutable (#24380).

plan 5;

throws-like 'sub f { } = 3', X::Assignment::RO, message => /'Sub (&f)'/;
throws-like 'my sub f { } = 3', X::Assignment::RO, message => /'Sub (&f)'/;
throws-like 'sub { } = 3', X::Assignment::RO, message => /'immutable Sub ('/;
throws-like 'class C { } = 3', X::Assignment::RO, message => /"'C' type object"/;
throws-like 'enum E <a b> = 3', X::Assignment::RO, message => /'Map ('/;
