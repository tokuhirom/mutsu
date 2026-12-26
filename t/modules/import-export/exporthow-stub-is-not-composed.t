use v6;
use Test;
use lib 't/lib';
use DeclareStubHow;

# A stub of a custom declarator announces the name; the HOW composes the type
# at its definition, not at the stub (#24730).

plan 4;

my ($after-stub, $after-definition);
stubby Child { ... }
BEGIN $after-stub = @StubHowLog::composed.join(' ');
stubby Child { has $.name }
BEGIN $after-definition = @StubHowLog::composed.join(' ');

stubby Later { ... }
stubby Parent { has Later $.child }
stubby Later { has $.name }

is Child.greet, 'hello', 'the definition is composed';
is Parent.new(child => Later.new(name => 'c')).child.name, 'c',
    'a class between the two uses the stub';
is $after-stub, '', 'the stub is not composed';
is $after-definition, 'Child', 'the definition is, where it stands';
