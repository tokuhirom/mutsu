use Test;

# A custom HOW `compose` that runs before its `callsame` sees the class as
# rakudo has it at that point: the class's roles are still queued in
# `roles_to_compose` and their private methods are not in the class's private
# method table yet. After `callsame` composition has happened (#21187).

plan 7;

my @seen;
role Collide { method !private() { } }
role Other { }
my role H {
    method compose(Mu \type) {
        @seen.push: 'private' ~~ type.^private_method_table;
        @seen.push: type.^private_method_names.join(' ');
        @seen.push: type.^roles_to_compose.map(*.^name).join(' ');
        callsame;
        @seen.push: 'private' ~~ type.^private_method_table;
        @seen.push: type.^roles_to_compose.elems;
    }
}
class Foo does Collide does Other {
    method !own() { }
    BEGIN Foo.HOW does H;
}

is @seen[0], False, 'a role private method is not in the table before callsame';
is @seen[1], 'own', '... only the class own private method is';
is @seen[2], 'Collide Other', 'roles_to_compose lists the queued roles';
is @seen[3], True, 'after callsame the role private method is composed in';
is @seen[4], 0, '... and roles_to_compose is empty';
is-deeply Foo.^private_method_names.sort.List, <own private>, 'the composed class has both';
is Foo.^roles_to_compose.elems, 0, 'roles_to_compose is empty after composition';
