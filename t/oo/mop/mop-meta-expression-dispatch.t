use Test;

plan 7;

class MetaExpr {
    method m { 42 }
}

# A call on a freshly produced instance enters the expression-receiver VM
# route, while a named variable uses the mutating-receiver route.
is MetaExpr.new.^find_method('m').name, 'm', 'expression receiver finds a method';
is MetaExpr.new.^can('m').elems, 1, 'expression receiver checks a method';
is MetaExpr.new.^find_method('absent').defined, False, 'missing method stays absent';
my $object = MetaExpr.new;

class MetaExprMixin { }
role MetaExprExtra { method extra { 9 } }
is MetaExprMixin.new.^mixin(MetaExprExtra).extra, 9, 'expression receiver mixes in a role';

role MetaExprOverride {
    method find_method(Mu $type, $name, *%) { "role:$name" }
}
MetaExpr.HOW does MetaExprOverride;
is (-> { $object })().^find_method('m'), 'role:m', 'HOW mixin overrides the builtin metamethod';

class MetaExprOwn {
    method ^can(Mu $type, Str $name) { "own:$name" }
}
is MetaExprOwn.new.^can('m'), 'own:m', 'user caret method stays ahead of HOW';

my $proc = run $*EXECUTABLE, '-e', q[class Spot { method m { 1 } }; Spot.new.^find_method('m')],
    :err, :out, :env(%*ENV, MUTSU_VM_STATS => 1);
my $err = $proc.err.slurp(:close);
$proc.out.slurp(:close);
my $sites = $err.lines.grep(*.contains('slow-path-sites:')).head // '';
nok $sites.contains('/find_method='), 'builtin HOW lookup avoids the by-name VM carrier';
