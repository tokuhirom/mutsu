use Test;

# An EVAL'd unit's `use lib`, `use` and `need` statements load their modules
# before the unit's CHECK-time validation, as rakudo runs them at BEGIN time,
# so the checks read what the modules really provide (#13441). The fixtures
# sit in a directory only the `use lib` of each unit names. Checked against
# rakudo.
plan 9;

my $dir = $?FILE.IO.parent(2).add('lib').add('eval-use-lib-ahead').Str;

# A `use lib` whose argument is a variable of the calling scope.
is EVAL(q[use lib $dir; use EvalLibAheadPlain; PlainT.k]), 7,
    'a type exported by a module found through a non-literal use lib';
is EVAL(q[use lib $dir; use EvalLibAheadPlain; sub f(PlainT $x) { $x.k }; f(PlainT)]), 7,
    '... is a parameter type';
my @dirs = $dir;
is EVAL(q[use lib @dirs; use EvalLibAheadPlain; PlainT.k]), 7, 'an array argument';

# A plain module past a `use lib` answers from its export stash.
is EVAL(q[use lib $dir; use EvalLibAheadBound; sub f(Alias $x) { $x + 1 }; f(41)]), 42,
    'a name bound into the export stash by code';
my @ran;
throws-like { EVAL q[use lib $dir; use EvalLibAheadBound; @ran.push: 1; sub f(Hidden $x) { }] },
    X::Parameter::InvalidType, 'a declaration the module does not export';

# `need` loads without importing.
throws-like { EVAL q[use lib $dir; need EvalLibAheadPlain; @ran.push: 1; sub f(PlainT $x) { }] },
    X::Parameter::InvalidType, 'a bare type name after need';
is EVAL(q[use lib $dir; need EvalLibAheadPlain; sub f(EvalLibAheadPlain::PlainT $x) { $x.k };
          f(EvalLibAheadPlain::PlainT)]), 7, 'its qualified name';
is EVAL(q[use lib $dir; need EvalLibAheadPlain; import EvalLibAheadPlain; PlainT.k]), 7,
    'an import after the need';

is @ran.elems, 0, 'the rejected units did not run';
