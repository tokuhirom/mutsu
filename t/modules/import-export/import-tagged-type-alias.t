use v6;
use lib $?FILE.IO.parent(3).add('lib');
use Test;

# A type exported only under a tag is imported by its bare name only by a
# `use` that names the tag, and `need` imports no exported type (#19906).
# The negative cases come first: each EVAL's `use` is lexical to it.

plan 9;

is EVAL(q:to/CODE/), True, 'need imports no exported type';
    need TagOnlyTypeExport;
    my \found = ::('Plain');
    found.so;    # handles the Failure
    found ~~ Failure;
    CODE

is EVAL(q:to/CODE/), True, 'a plain use does not import a tag-only type';
    use TagOnlyTypeExport;
    my \found = ::('Tagged');
    found.so;    # handles the Failure
    found ~~ Failure;
    CODE

throws-like q:to/CODE/, X::Parameter::InvalidType, 'nor may a parameter name it';
    use TagOnlyTypeExport;
    sub f(Tagged $t) { $t }
    CODE

is EVAL(q:to/CODE/), 'tagged', 'need leaves the qualified name';
    need TagOnlyTypeExport;
    sub f(TagOnlyTypeExport::Tagged $t) { $t.who }
    f(TagOnlyTypeExport::Tagged.new);
    CODE

is EVAL(q:to/CODE/), 'plain', 'a plain use imports the DEFAULT type';
    use TagOnlyTypeExport;
    sub f(Plain $p) { $p.who }
    f(Plain.new);
    CODE

is EVAL(q:to/CODE/), True, 'a re-use of the loaded module still leaves the tag-only type out';
    use TagOnlyTypeExport;
    my \found = ::('Tagged');
    found.so;    # handles the Failure
    found ~~ Failure;
    CODE

is EVAL(q:to/CODE/), 'tagged', 'a use naming the tag imports the tagged type';
    use TagOnlyTypeExport :extra;
    sub f(Tagged $t) { $t.who }
    f(Tagged.new);
    CODE

is EVAL(q:to/CODE/), 'tagged', 'by indirect lookup too';
    use TagOnlyTypeExport :extra;
    ::('Tagged').who;
    CODE

is EVAL(q:to/CODE/), 'tagged plain', ':ALL imports both';
    use TagOnlyTypeExport :ALL;
    Tagged.who ~ ' ' ~ Plain.who;
    CODE
