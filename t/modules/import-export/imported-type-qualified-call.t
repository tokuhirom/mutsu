use Test;
use lib 't/lib';
use QualifiedImportCollision::User;

plan 4;

my $maker = Maker.new;
is $maker.named('text'), 'class:text',
    'the lexically imported class wins over the enclosing namespace';
is $maker.only-class, 'class only', 'a qualified call reaches a member exclusive to the class';
dies-ok { $maker.only-module },
    'a missing class member does not fall through to the module';
is $maker.explicit-module('text'), 'module:text', 'the fully qualified module routine still works';
