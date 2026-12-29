use Test;
use lib 't/lib';

# LibTmux: a parameter typed by an imported class that has the name of a core
# class, with that class as its default, in a module that another unit `need`s.

use CoreNamedDefault::Top;
use CoreNamedDefault::User;

plan 5;

my $name = 'CoreNamedDefault::Type::Cancellation';

ok CoreNamedDefault::Top.loaded, 'the module loads under a unit that needs it';
is named(), $name, 'the default of a named parameter';
is positional(1).^name, $name, 'the default of a positional parameter';
is Holder.new.m, $name ~ '5', 'the default in a method';
is Holder.new.a.v, 5, 'the default of an attribute';
