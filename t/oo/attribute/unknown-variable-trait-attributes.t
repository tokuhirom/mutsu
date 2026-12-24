use Test;

plan 4;

# unknown trait
{
    my $e = do { try EVAL 'my $x is nosuch = 3'; $! };
    isa-ok $e, X::Comp::Trait::Unknown;
    is $e.type, 'is', '.type';
    is $e.subtype, 'nosuch', '.subtype';
    is $e.declaring.trim, 'variable', '.declaring';
}
