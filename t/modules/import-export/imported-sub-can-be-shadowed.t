use Test;
use lib 't/lib';

# A sub of an inner scope hides an imported one. In the scope of the `use`
# itself it is a redeclaration.

plan 5;

use Issue8214ImportShadow <shadowed>;
{
    sub shadowed() { "local" }
    is shadowed(), "local", 'an inner sub shadows a sub EXPORT import';
    is &shadowed(), "local", 'the inner declaration also owns the code symbol';
}

use Issue8214StaticExport;
{
    sub static-shadow() { "local" }
    is static-shadow(), "local", 'an inner sub shadows a regular export';
}

throws-like q[
    use lib 't/lib';
    use Issue8214StaticExport;
    sub static-shadow() { "local" }
], X::Redeclaration, 'a sub beside the import of its name is a redeclaration';

throws-like {
    EVAL 'sub issue8214-duplicate() { 1 }; sub issue8214-duplicate() { 2 }'
}, X::Redeclaration, 'two local declarations still raise redeclaration';
