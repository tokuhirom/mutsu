use Test;

# `method backtrace(Exception:D:)`: a type object is refused with the `:D`
# invocant error, not X::Method::NotFound (#20627).

plan 7;

throws-like { Exception.backtrace }, X::Parameter::InvalidConcreteness,
    'Exception.backtrace refuses the type object';
throws-like { X::AdHoc.backtrace }, X::Parameter::InvalidConcreteness,
    'a built-in exception type object is refused too';

class E is Exception { }
throws-like { E.backtrace }, X::Parameter::InvalidConcreteness,
    'a user subclass type object is refused too';

try E.backtrace;
like $!.message, /'type object of type ' \'E\'/, 'the message names the type object';
like $!.message, /'instance of type' \s+ \'Exception\'/, '... and the declaring type';

class F is Exception { method backtrace { 'own' } }
is F.backtrace, 'own', 'a class with its own backtrace method keeps it';

lives-ok { E.new.backtrace }, 'an instance still answers backtrace';
