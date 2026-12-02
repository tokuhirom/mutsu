use v6;
use lib $?FILE.IO.parent(3).add('lib');
use Test;

# A type exported only under a tag is imported by its bare name only by a
# `use` that names the tag, and `need` imports no exported type (#19906).

plan 7;

# The negative cases come first: each EVAL's `use` is lexical to it.

throws-like q:to/CODE/, X::Undeclared::Symbols, 'need imports no exported type';
    need TagOnlyTypeExport;
    Plain.who;
    CODE

throws-like q:to/CODE/, X::Undeclared::Symbols, 'a plain use does not import a tag-only type';
    use TagOnlyTypeExport;
    Tagged.who;
    CODE

throws-like q:to/CODE/, X::Parameter::InvalidType, 'nor may a parameter name it';
    use TagOnlyTypeExport;
    sub f(Tagged $t) { $t }
    CODE

is EVAL(q:to/CODE/), 'tagged', 'the qualified name always resolves';
    need TagOnlyTypeExport;
    TagOnlyTypeExport::Tagged.who;
    CODE

is EVAL(q:to/CODE/), 'plain', 'a plain use imports the DEFAULT type';
    use TagOnlyTypeExport;
    Plain.who;
    CODE

is EVAL(q:to/CODE/), 'tagged', 'a use naming the tag imports the tagged type';
    use TagOnlyTypeExport :extra;
    sub f(Tagged $t) { $t.who }
    f(Tagged.new);
    CODE

is EVAL(q:to/CODE/), 'tagged plain', ':ALL imports both';
    use TagOnlyTypeExport :ALL;
    Tagged.who ~ ' ' ~ Plain.who;
    CODE
