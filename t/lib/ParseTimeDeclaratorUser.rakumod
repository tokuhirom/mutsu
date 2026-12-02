# Fixture for t/lang/parsing/slang-declarator-in-module-compile.t (ADR-19903):
# a module whose own compile uses the declarator slang of
# ParseTimeDeclaratorSlang, whose roles are lexical to that module.
use ParseTimeDeclaratorSlang;
unit module ParseTimeDeclaratorUser;

class Greeter is export {
    counted hello { 'hi' }
}
