use Test;

# #19893: a core type name (`Instant`, `Str`) means the core type. A user
# class or grammar whose `::`-tail spells it (`My::Instant`) used to answer
# for it when the parent chain was resolved, so the core type's `.^mro`
# picked up the user class's parents.

plan 6;

grammar My::Instant { token TOP { x } }
class Other::Str is Hash { }

is now.^mro.map(*.^name).join(' '), 'Instant Cool Any Mu',
    'an Instant value keeps the core mro';
is Instant.^mro.map(*.^name).join(' '), 'Instant Cool Any Mu',
    '... and so does the type object';
is "a".^mro.map(*.^name).join(' '), 'Str Cool Any Mu',
    'a Str is not taken for Other::Str';
is (now - now).^mro.map(*.^name).join(' '), 'Duration Cool Any Mu',
    'a Duration keeps the core mro';
is My::Instant.^mro.map(*.^name).join(' '), 'My::Instant Grammar Match Capture Cool Any Mu',
    'the user grammar keeps its own mro';
ok My::Instant.parse('x'), '... and still parses';
