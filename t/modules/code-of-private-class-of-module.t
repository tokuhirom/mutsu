use v6;
use Test;
use lib 't/lib';
use PrivateClassRoutines;

# `&Private::write` in a loaded module names the routine of the module's
# `my class Private` (Cairo hands such a method to C as a callback).

plan 4;

is PrivateClassRoutines::method-of().name, "write", "an our method";
is PrivateClassRoutines::sub-of()(2), "plain 2", "an our sub";
is PrivateClassRoutines::User.sub-of()(3), "plain 3", "from a method of another class";
is PrivateClassRoutines::User.call, "plain 1", "called by name";
