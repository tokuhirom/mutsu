use v6;
use Test;

# Rakudo's setting still declares `from-json` and `to-json` (deprecated, in
# favour of JSON::Fast and friends) as wrappers over `Rakudo::Internals::JSON`,
# so they resolve with no `use` (#21776: App::MoarVM::HeapAnalyzer and
# Module::Toolkit call `from-json` without importing a JSON module).

plan 7;

is-deeply from-json(q<{"a":[1,2]}>), { a => [1, 2] }, 'from-json with no use';
is to-json({ a => 1 }), '{"a":1}', 'to-json is compact by default';
is to-json([1, { b => 2 }]), '[1,{"b":2}]', 'to-json nests';
ok to-json({ a => 1 }, :pretty).contains("\n"), 'to-json takes :pretty';
is-deeply from-json(to-json({ x => [True, Any, 1.5] })), { x => [True, Any, 1.5] },
    'round trip';

{
    # A program's own `from-json` wins over the core one.
    sub from-json($) { 'mine' }
    is from-json('[]'), 'mine', 'a declared from-json shadows the core sub';
}

# Each call is reported as deprecated at exit, as rakudo does.
my $proc = run $*EXECUTABLE, '-e', 'from-json("[]")', :out, :err;
like $proc.err.slurp(:close), /'Sub from-json (from GLOBAL) seen at:'/,
    'the call is reported as deprecated';
