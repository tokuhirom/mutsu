use Test;

# #20089: a call to a routine whose trait comes from a module (Deps'
# `is injected`) is not refuted at CHECK time against the signature as
# written. The trait rewrites the parameters' `$!flags` (optional) and wraps
# the routine, so rakudo runs the call. A Parameter with a role mixed in
# reports the optionality its `$!flags` word holds. Expectations are rakudo
# 2026.11's.

plan 8;

my $lib = $*PROGRAM.parent.parent.parent.add('fixtures/imported-opt-trait/lib').absolute;

sub run-code(Str $code) {
    my $p = run $*EXECUTABLE, '-I', $lib, '-e', $code, :out, :err;
    my $out = $p.out.slurp(:close);
    my $err = $p.err.slurp(:close);
    ($out, $err, $p.exitcode)
}

{
    my ($out, $err, $exit) = run-code 'use OptTrait; sub f(Int $x) is opt { say $x }; f()';
    is $out, "42\n", 'an imported flag-rewriting trait: the call runs';
    unlike $err, /'will never work'/, '... with no CHECK-time refutation';
    is $exit, 0, '... and succeeds';
}

{
    my ($out, $err, $exit) = run-code 'use OptTrait; sub f(Int $x) is opt { say $x }; f(7)';
    is $out, "7\n", '... and passes an argument given';
}

{
    my ($out, $err, $exit) = run-code
        'use OptTrait; sub f(Int $x) is opt { }; say &f.signature.params[0].optional; say &f.signature.params[0].^name';
    is $out, "True\nParameter+\{Injected\}\n", 'a Parameter with a role mixed in reports its flags';
}

{
    # A no-op imported trait leaves the signature as written. The call fails
    # at run time either way; mutsu cannot run the trait before CHECK, so it
    # leaves the call to the binder instead of refuting it.
    my ($out, $err, $exit) = run-code 'use OptTrait; say 1; sub f(Int $x) is noop { }; f("a")';
    isnt $exit, 0, 'an imported no-op trait: the call still fails';
}

# The unit's own trait still runs before CHECK, so the refutation is judged.
{
    my ($out, $err, $exit) = run-code
        'multi trait_mod:<is>(Routine $r, :$noop!) { }; say 1; sub f(Int $x) is noop { }; f("a")';
    is $out, '', "the unit's own no-op trait: nothing runs";
    like $err, /'===SORRY!===' .* 'Calling f(Str) will never work'/, '... the call is refuted';
}
