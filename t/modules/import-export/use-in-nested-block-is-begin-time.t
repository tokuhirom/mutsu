# Raku performs `use` at BEGIN time, so a module `use`d inside a block that has
# not run yet is still visible to code that runs first. mutsu compiles `use` to
# a runtime `OpCode::UseModule`, so the load used to happen only when control
# reached the block -- and because an unresolved `::`-qualified bareword is
# answered with a fabricated stub rather than an error, the divergence was
# silent: `X::BeginUse::Marker.^name` answered the *written* name instead of the
# module-composed one (GH #8201).
#
# The fix hoists only the *load* (`OpCode::PreloadModule`, `compiler::begin_use`).
# The import stays at the `use`'s own run position, where Raku scopes it -- the
# constraint `roast/S11-modules/lexical.t` pins and this file re-asserts below.
use lib 't/lib';
use Test;

plan 13;

# The issue's repro: the `use` is earlier in FILE order but later in RUN order.
my &later = { use BeginUseFixture; };

is X::BeginUse::Marker.^name, 'BeginUseFixture::X::BeginUse::Marker',
   'a type from a module used in a not-yet-run block resolves to its composed name';

ok X::BeginUse::Marker ~~ Exception,
   'the preloaded type is the real type object, not a fabricated stub';

# The load is hoisted; the import is not.
nok defined(::('&begin-use-probe')),
    'the nested use does not leak its import into the enclosing scope';

later();

# `throws-like`'s two arguments both evaluate before the block is invoked, so
# the type reference is read before the block's `use` has run. This is the shape
# that kept JSON::Tiny's upstream `t/01-parse.t` at 92/93.
throws-like {
    use BeginUseFixture;
    die X::BeginUse::Marker.new,
}, X::BeginUse::Marker;

# A module that cannot be found refuses the unit before it runs anything,
# whatever block names it (#24339).
for 'my &never = { use No::Such::Module; }', 'sub never { use No::Such::Module }',
    'if 0 { need No::Such::Module }', 'need No::Such::Module' -> $code {
    my $p = run $*EXECUTABLE, '-e', "say 'ran'; $code", :out, :err;
    is $p.out.slurp(:close), '', "nothing runs: $code";
    like $p.err.slurp(:close), /'===SORRY!===' .* 'Could not find No::Such::Module in'/, 'the error';
}
{
    my $p = run $*EXECUTABLE, '-e', 'say "ran"; if 0 { require No::Such::Module }', :out, :err;
    is $p.out.slurp(:close), "ran\n", '`require` looks for its module when it runs';
}
