use Test;

plan 5;

class Dog { method kind { 'dog' } }

{
    my &before = { Dog.kind };
    is before(), 'dog', 'a closure initially reads the outer type';

    my \Dog = class { method kind { 'puppy' } };
    is before(), 'dog', 'the later sigilless binding does not change that closure';
    is Dog.kind, 'puppy', 'the binding is visible after its declaration';

    my &after = { Dog.kind };
    is after(), 'puppy', 'a later closure captures the binding';
}

my &escaped;
{
    my &before = { Dog.kind };
    my \Dog = class { method kind { 'kit' } };
    &escaped = &before;
}
is escaped(), 'dog', 'the early type binding survives its creating block';
