use Test;
use lib 't/lib';

# A sub declared in a block inside the one of the `use` wins over the import,
# for a bare call.

plan 3;

{
    use Issue8214ImportShadow <shadowed>;
    {
        sub shadowed() { "local" }
        is shadowed(), "local", 'an inner sub shadows a sub EXPORT import';
    }
    is shadowed(), "imported", 'outside of its block the import is back';
}

{
    use Issue8214ImportShadow <shadowed>;
    is shadowed(), "imported", 'a sibling block without the sub keeps the import';
}
