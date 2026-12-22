use v6;
use lib $*PROGRAM.parent(2).add('lib-needed-class-core-type');
use Test;

plan 3;

# NDT.rakumod declares `our constant DateTime = NDT::DateTime` after it
# `need`s the file that declares `class NDT::DateTime`. That file has its own
# lexical scope: inside the class's methods a bare `DateTime` is still the
# core type (NepaliDateTime, #22966).
use NDT;

is NDT::DateTime.new.who, 'DateTime',
    'a class from a needed file does not see the needing module\'s constant';
is NDT::DateTime.new.core.second, 0.25,
    'the bare core type builds a core DateTime there';
is DateTime.^name, 'DateTime', 'the importer still sees the core type';
