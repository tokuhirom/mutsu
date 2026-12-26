use Test;
use lib 't/lib';

# An imported type with the name of a core type, as a parameter's type and
# default: the default is that type, not the core's (LibTmux, #24418).
plan 5;

use CoreNamedTypeUser;

is named(), 'CoreNamedType::Cancellation', 'named parameter';
is positional(), 'CoreNamedType::Order', 'positional parameter';
is Runner.run, 'CoreNamedType::Cancellation', 'method';

{
    use CoreNamedType;
    sub here(Cancellation $c = Cancellation) { $c.^name }
    is here(), 'CoreNamedType::Cancellation', 'imported in a block';
}

throws-like 'sub f(Int $x = Cancellation) { }; f()', X::Parameter::Default::TypeCheck,
    'the core type is still refused for a parameter it does not fit';
