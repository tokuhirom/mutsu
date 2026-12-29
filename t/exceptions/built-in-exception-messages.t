use Test;

# The messages rakudo's built-in exception classes make of their attributes,
# for exceptions that a program builds itself (#25455).

plan 9;

sub text($exception) { $exception.message.lines.join(' ') }

subtest 'attributes that must be given' => {
    plan 5;
    throws-like { X::Assignment::RO.new }, X::Attribute::Required, name => '$!value';
    throws-like { X::Symbol::Kind.new }, X::Attribute::Required;
    throws-like { X::Enum::NoValue.new(type => 3) }, X::Attribute::Required, name => '$!value';
    is X::Assignment::RO.new(value => 5).message, 'Cannot modify an immutable Int (5)', 'given';
    ok X::Assignment::RO.^attributes.first(*.name eq '$!value').required, 'introspection';
}

subtest 'type objects whose message reads nothing' => {
    plan 4;
    is X::ParametricConstant.message, 'Parameterization of constants is forbidden', 'core';
    is X::Syntax::Name::Null.message, 'Name component may not be null', 'syntax';
    is CX::Next.message, '<next control exception>', 'control';
    dies-ok { X::OutOfRange.message }, 'one that reads attributes';
}

subtest 'type checks' => {
    plan 13;
    my %failed = got => 'a', expected => Int;
    is X::TypeCheck::Binding::Parameter.new(|%failed, symbol => '$x').message,
        q[Type check failed in binding to parameter '$x'; expected Int but got Str ("a")], 'parameter';
    is X::TypeCheck::Binding::Parameter.new(|%failed, constraint => True).message,
        'Constraint type check failed in binding to anonymous parameter; expected Int but got Str ("a")',
        'constraint of an anonymous parameter';
    is X::TypeCheck::Binding.new(|%failed, symbol => '$x').message,
        q[Type check failed in binding to '$x'; expected Int but got Str ("a")], 'binding';
    is X::TypeCheck::Assignment.new(symbol => '$x', got => 3, expected => Int).message,
        'Type check failed in assignment to $x; expected Int but got 3', 'value of the expected type';
    is X::TypeCheck::Binding.new(got => Int, expected => Int).message,
        'Type check failed in binding; expected type Int cannot be itself', 'type against itself';
    is X::TypeCheck::Return.new(got => Int, expected => Int).message,
        'Type check failed for return value; expected return type Int cannot be itself (perhaps returning a :D type object?)',
        'return type against itself';
    my $unset = X::TypeCheck.new(operation => 'x');
    ok $unset.got =:= Nil, 'got is Nil by default';
    is $unset.message, 'Type check failed in x; expected Nil but got Nil', 'nothing given';
    is X::TypeCheck.new(operation => 'x', got => Nil, expected => Str).message,
        'Type check failed in x; expected Str but got Nil (Nil)', 'Nil given';
    is X::TypeCheck::Argument.new(
            objname => 'f', arguments => <Int Str>, signature => '(Int $x)', protoguilt => False).message,
        'Calling f(Int, Str) will never work with declared signature (Int $x)', 'argument';
    is X::TypeCheck::Argument.new(
            objname => 'f', arguments => <Int Str>, signature => '(Int $x)', protoguilt => True).message,
        'Calling f(Int, Str) will never work with signature of the proto (Int $x)', 'argument of a proto';
    is X::TypeCheck::Attribute::Default.new(name => 'x', operation => 'assign').operation, 'assign',
        'operation of an attribute default';
    nok X::TypeCheck::Splice.new.operation.defined, 'operation of a splice';
}

subtest 'classes that had no message' => {
    plan 9;
    is text(X::Parameter::InvalidConcreteness.new(expected => 'Int', got => 'Int', routine => 'f',
            param => '$x', should-be-concrete => True, param-is-invocant => False)),
        q[Parameter '$x' of routine 'f' must be an object instance of type 'Int', not a type object of type 'Int'. Did you forget a '.new'?],
        'concreteness of a parameter';
    is text(X::Parameter::InvalidConcreteness.new(expected => 'Int', got => 'Int', routine => 'f',
            param => '', should-be-concrete => False, param-is-invocant => True)),
        q[Invocant of method 'f' must be a type object of type 'Int', not an object instance of type 'Int'. Did you forget a 'multi'?],
        'concreteness of an invocant';
    is X::Supply::Combinator.new(combinator => 'zip').message,
        'Can only use zip to combine defined Supply objects', 'supplies';
    is text(X::Syntax::Variable::BadType.new(type => Int)),
        "Class 'Int' is insufficiently type-like to qualify a variable. Did you mean 'class'?", 'type of a variable';
    is X::Syntax::Variable::ConflictingTypes.new(outer => Int, inner => Str).message,
        'Str not allowed here; variable list already declared with type Int', 'two types';
    is text(X::Syntax::Number::LiteralType.new(varname => '$x', vartype => Num, value => 3)),
        'Cannot assign a literal of type Int (3) to a variable ($x) of type Num. You can declare the variable to be of type Real, or try to coerce the value with 3.Num or Num(3), or just write the value as 3e0.',
        'literal';
    is text(X::Syntax::Number::LiteralType.new(varname => '$x', vartype => num, value => 3, native => True)),
        'Cannot assign a literal of type Int (3) to a native variable ($x) of type num. You can declare the variable to be of type Real, or try to coerce the value with 3.Num or Num(3).',
        'literal for a native variable';
    is X::Syntax::Regex::UnrecognizedBoundary.new(boundary => 'x').message,
        "Unrecognized regex boundary '<|x>'. The known boundaries are '<|w>' (word) and '<|c>' (codepoint).",
        'regex boundary';
    is X::IO::Mkdir.new(path => 'p', mode => '644', os-error => 'e').message,
        "Failed to create directory 'p' with mode '0o1204': e", 'mode that is a string';
}

subtest 'attributes that were ignored' => {
    plan 15;
    is X::Syntax::Variable::MissingInitializer.new(what => 'attribute', type => 'Int:D').message,
        'Attribute definition of type Int:D needs to be marked as required or given an initializer',
        'initializer of an attribute';
    is X::Adverb.new(what => 'slice', source => '@a', unexpected => <a b>).message,
        "2 unexpected adverbs ('a', 'b') passed to slice on '@a'.", 'adverbs';
    is X::Cannot::Lazy.new(action => 'push', what => 'List').message,
        'Cannot push a lazy list onto a List', 'lazy list';
    is X::OutOfRange.new(what => 'i', got => (1, 2), range => 0..5).message,
        'i out of range. Is: (1 2), should be in 0..5', 'range';
    is text(X::Redeclaration.new(symbol => 'f', what => 'routine', postfix => '(in x)')),
        "Redeclaration of routine 'f' (in x). Did you mean to declare a multi-sub?", 'postfix';
    is X::IO::Closed.new(trying => 'get').message, "Cannot do 'get' on a closed handle", 'closed';
    is X::Import::MissingSymbols.new(from => 'M', missing => <a b>).message,
        "Trying to import from 'M', but the following symbols are missing: a, b", 'missing symbols';
    is X::Hash::Store::OddNumber.new(found => 1, last => Int).message,
        "Odd number of elements found where hash initializer expected:\nOnly saw: type object 'Int'", 'odd number';
    is X::Does::TypeObject.new(type => Int, nameds => { a => 1 }).message,
        "Cannot use 'does' operator on a type object Int.\nAdditional named parameters: \{:a(1)}.", 'nameds';
    is X::Syntax::Regex::QuantifierValue.new(empty-range => True).message,
        'Cannot use empty Range as quantifier', 'quantifier';
    is X::Syntax::Variable::MissingInitializer.new(what => 'variable', type => 'Int:D', maybe => True).message,
        'Variable definition of type Int:D may need to be given an initializer', 'initializer';
    is X::Signature::Placeholder.new(placeholder => '$^a').message,
        q[Placeholder variable '$^a' cannot override existing signature], 'placeholder';
    is X::Str::Sprintf::Directives::BadType.new(directive => 'd', type => 'Str', value => 'v', format => '%d').message,
        "Directive %d not applicable for value of type Str (v) in format '%d'", 'directive';
    is X::ControlFlow::Return.new(out-of-dynamic-scope => True).message,
        'Attempt to return outside of immediately-enclosing Routine (i.e. `return` execution is outside the dynamic scope of the Routine where `return` was used)',
        'return';
    is X::NotParametric.new(type => (1, 2)).message, 'List cannot be parameterized', 'List is not Array';
}

subtest 'X::Method::NotFound' => {
    plan 5;
    is X::Method::NotFound.new(method => 'foo', typename => 'Str', invocant => 'hello').message,
        "No such method 'foo' for string 'hello'", 'string';
    is X::Method::NotFound.new(method => 'uk', typename => 'Str', invocant => 'x').message,
        "No such method 'uk' for string 'x'. Did you mean 'uc'?", 'similar name';
    is X::Method::NotFound.new(method => 'foo', typename => 'Int', invocant => 42, private => True).message,
        "No such private method '!foo' for invocant of type 'Int'", 'private';
    is X::Method::NotFound.new(method => 'foo', typename => 'Int', invocant => 42, addendum => 'Really.').message,
        "No such method 'foo' for invocant of type 'Int'. Really.", 'addendum';
    is text(X::Method::NotFound.new(method => 'foo', typename => 'Int', invocant => 42, containerized => True)),
        "No such method 'foo' for invocant of type 'Int'. You actually called 'foo' on a container, was that what you intended?",
        'container';
}

is X::IO::Mkdir.new.gist, 'Unthrown X::IO::Mkdir with no message', 'gist without a message';

subtest 'thrown errors keep their text' => {
    plan 3;
    throws-like { my Int $x = "a" }, X::TypeCheck::Assignment,
        message => 'Type check failed in assignment to $x; expected Int but got Str ("a")';
    throws-like { sub f(Int:D $x) { }; f(Int) }, X::Parameter::InvalidConcreteness,
        message => /"Parameter '\$x' of routine 'f' must be an object instance of type 'Int'"/;
    throws-like { 5.uk }, X::Method::NotFound, message => /"No such method 'uk' for invocant of type 'Int'"/;
}

is X::TypeCheck.new(operation => 'x', got => 3, expected => Str).gotn, 'Int (3)', 'gotn';
