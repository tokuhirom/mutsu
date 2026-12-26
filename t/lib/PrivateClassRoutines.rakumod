unit module PrivateClassRoutines;

my class Private {
    our method write($x) { "wrote $x" }
    our sub plain($x) { "plain $x" }
}
our sub method-of() { &Private::write }
our sub sub-of() { &Private::plain }
our class User { method sub-of { &Private::plain }; method call { Private::plain(1) } }
