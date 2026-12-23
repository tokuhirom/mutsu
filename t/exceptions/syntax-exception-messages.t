use Test;

# `X::Syntax::*.new(...).message` answers rakudo's wording.
my @rows =
    (X::Syntax::Malformed.new(what => 'w'), 'Malformed w'),
    (X::Syntax::Extension::Null.new, 'Null operator is not allowed'),
    (X::Syntax::UnlessElse.new(keyword => 'k'), '"unless" does not take "k", please rewrite using "if"'),
    (X::Syntax::Perl5Var.new(name => 'N'), 'Weird unrecognized variable name: N'),
    (X::Syntax::Extension::Category.new(category => 'cat'), "Cannot add tokens of category 'cat'"),
    (X::Syntax::Variable::Numeric.new(what => 'w'), 'Cannot declare a numeric w'),
    (X::Syntax::Type::Adverb.new(adverb => 'a'), "Cannot use adverb a on a type name (only 'ver', 'auth' and 'api' are understood)"),
    (X::Syntax::Regex::Adverb.new(adverb => 'a', construct => 'con'), 'Adverb a not allowed on con'),
    (X::Syntax::Regex::UnrecognizedMetachar.new(metachar => 'M'), 'Unrecognized regex metacharacter M (must be quoted to match literally)'),
    (X::Syntax::Regex::SolitaryQuantifier.new, 'Quantifier quantifies nothing'),
    (X::Syntax::NegatedPair.new(key => 'K'), "Argument not allowed on negated pair with key 'K'"),
    (X::Syntax::Number::RadixOutOfRange.new(radix => 40), 'Radix 40 out of range (allowed: 2..36)'),
    (X::Syntax::NonAssociative.new(left => 'L', right => 'R'), "Operators 'L' and 'R' are non-associative and require parentheses"),
    (X::Syntax::CannotMeta.new(meta => 'X', operator => 'op', dba => 'dba', reason => 'why'), 'Cannot X op because dba operators are why'),
    (X::Syntax::Name::Null.new, 'Name component may not be null'),
    (X::Syntax::NoSelf.new(variable => 'v'), "Variable v used where no 'self' is available"),
    (X::Syntax::BlockGobbled.new(what => 'w'), "Function 'w' needs parens to avoid gobbling block"),
    (X::Syntax::Regex::SpacesInBareRange.new, 'Spaces not allowed in bare range.');

plan +@rows;
is .[0].message, .[1], .[0].^name for @rows;
