use Test;
use lib 't/lib-qualified-enum-short-export';
use QES::Level;
use QES::Conf;

# `enum QES::Level is export` imports the short name `Level` (LogP6). It is a
# valid parameter type, and an omitted optional `Level` parameter binds the
# declared `QES::Level` type object, which a `QES::Level`-typed attribute
# declared in another module accepts.

plan 5;

sub f(Level $x) { $x }
is f(Level::debug), 'debug', 'the imported short name is a parameter type';

sub g(Level :$level) { $level }
ok g() =:= QES::Level, 'an omitted Level parameter binds the QES::Level type object';
is g().^name, 'QES::Level', '... whose name is the declared one';

sub h(Level :$level) { QES::Conf.new(:$level) }
ok h().level =:= QES::Level, 'it passes the attribute check in another module';
is h(:level(Level::trace)).level, 'trace', 'a passed value still binds';
