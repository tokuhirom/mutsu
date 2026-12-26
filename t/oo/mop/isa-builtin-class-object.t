use Test;

# `.isa` of an object of a built-in class knows the classes above it.

plan 8;

is-deeply Duration.new(1).isa(Cool), True, 'a Duration is Cool';
is-deeply Duration.new(1).isa('Cool'), True, 'by name';
is-deeply now.isa(Cool), True, 'an Instant is Cool';
is-deeply Duration.new(1).isa(Real), False, 'a role is no class above it';
is-deeply Duration.new(1).isa(Any), True, 'Any';
is-deeply Date.today.isa(Cool), False, 'a Date is not Cool';
is-deeply X::AdHoc.new.isa(Exception), True, 'an exception';
is-deeply 'a'.IO.isa(Cool), True, 'an IO::Path';
