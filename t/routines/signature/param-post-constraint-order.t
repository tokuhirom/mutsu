use Test;

# A parameter is `param_var trait* post_constraint*`, where a post-constraint is
# a `where` clause or a `(...)` / `[...]` sub-signature (found by the REA-only
# ecosystem sweep: Proc::Feed, App::ecogen, Test::Fuzz).

plan 7;

sub copy-unpack(@command is copy [$cmd, *@args]) {
    @command.push('x');
    "$cmd|{@args.elems}|{@command.elems}"
}
is copy-unpack(<a b c>), 'a|2|4', 'is copy before a [...] sub-signature';

sub copy-named-unpack($h is copy (:$a)) { $a }
is copy-named-unpack(%(a => 7)), 7, 'is copy before a (...) sub-signature';

sub with-default(@m is copy [$, *@] = (1, 2, 3)) { @m.elems }
is with-default(), 3, 'trait, sub-signature and default together';

sub where-then-unpack($x where Hash (:$a)) { $a }
is where-then-unpack(%(a => 5)), 5, 'where clause before a sub-signature';

sub named-where-unpack(:$fuzzed! where Map|List (:$returns, :&test)) { $returns }
is named-where-unpack(fuzzed => %(returns => 9)), 9,
    'required named parameter with where and sub-signature';

throws-like { where-then-unpack([1]) }, X::TypeCheck::Binding::Parameter,
    'the where clause still constrains the argument';

# A trait argument must follow the trait name directly.
sub rw-arg($x is raw) { $x }
is rw-arg(3), 3, 'a plain trait still parses';
