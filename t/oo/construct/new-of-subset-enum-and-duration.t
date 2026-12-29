use Test;

# What `.new` makes of a subset, an enum and `Duration`.

subset Text of Str;
throws-like { Text.new('a') }, X::Constructor::Positional, 'a subset of Str and a positional';
subset Either of Junction;
is Either.new('any', (1, 2)).gist, 'any(1, 2)', 'a subset of Junction';
role Shape { method sides { 3 } }
subset Figure of Shape;
is Figure.new.sides, 3, 'a subset of a role';

enum Colour <red green>;
throws-like { Colour.new(1) }, Exception, message => /'Too many positionals passed; expected 1 argument but got 2'/,
    'an enum and a positional';
throws-like { red.new(1) }, Exception, message => /'Too many positionals'/, 'a value of it';
throws-like { Colour.new }, Exception, message => /'insufficiently type-like'/, 'an enum alone';

throws-like { Duration.new(Int) }, Exception, 'Duration.new of an undefined number';
throws-like { Duration.new(1i) }, X::Numeric::Real, 'and of a complex one';
is Duration.new(1.5), 1.5, 'and of a number';

is 1.5.Rat(Int), 1.5, 'the type object of a number as the epsilon of a Rat';
throws-like { 2e0.base(1i) }, X::TypeCheck::Binding::Parameter, 'a complex radix of a Num';
throws-like { 5.5.base(1i) }, X::Multi::NoMatch, 'and of a Rat';
throws-like { 10.polymod({ a => 1 }).eager }, X::Multi::NoMatch, 'polymod of a hash';

ok "a".IO ~~ ("a" but role { }), 'a path against a string with a role';
nok "b".IO ~~ ("a" but role { }), 'of another text';

done-testing;
