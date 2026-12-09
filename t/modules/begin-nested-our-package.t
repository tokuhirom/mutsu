use Test;

plan 6;

# An `our` package declared in a block or a routine composes when the parser
# closes it, as rakudo composes it, so a parse-time BEGIN of that scope (or of
# a scope inside it) reaches it by name (ADR-20414, ADR-19959 §2.1). None of
# the enclosing routines is called before the checks.

my ($in-sub, $in-block, $inner, $type);
sub f { class NestedInSub { method m { 'm' } }; BEGIN $in-sub = NestedInSub.new.m }
is $in-sub, 'm', 'a class of a routine, reached by a BEGIN of the routine';

{ role NestedRole { method r { 'r' } }; BEGIN $in-block = NestedRole.^name }
is $in-block, 'NestedRole', 'a role of a block';

{ class NestedOuter { }; { BEGIN $inner = NestedOuter.^name } }
is $inner, 'NestedOuter', 'a class of an enclosing block';

{ class NestedType { has $.v = 3 }; BEGIN $type = NestedType }
is $type.new.v, 3, 'the BEGIN holds the package the unit uses';
ok $type === NestedType, 'the same type object';

is NestedInSub.new.m, 'm', 'the package is the global one after the run';
