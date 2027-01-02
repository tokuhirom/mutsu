unit module RoleBodyBesideFileVars;

# Variables of the file that the bodies of its roles declare again.
my &v = { 10 };
my $s = 10;

our sub of-file { v() ~ $s }

role Code is export { my &v = { 77 }; method m { v() }; method e { EVAL q{v()} } }
role CodeLater is export { my &v; &v = { 77 }; method m { v() } }
role CodeBound is export { my &v := { 77 }; method m { v() } }
role ScalarLater is export { my $s; $s = 77; $s++; method m { $s } }
role Rule is export { my &v = { 77 }; has $.q = v(); token t { <?{ $*seen = v() }> } }
role Plain is export { my @a = v(), $s; method m { @a.join('-') ~ v() } }
