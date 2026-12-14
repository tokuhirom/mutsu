use v6;
use lib 't/lib-imported-multi-core-routine';
use Test;

# A module's proto-less `multi await(Fut $f) is export` adds a candidate to
# CORE's `await`: after the import, `await $promise` still reaches the core
# candidates, both in the importer and inside the module. Found with the
# Future distribution. Identical under raku.

use CoreMultiAwait;

plan 7;

is await(Fut.new(v => 1)), "fut 1", "imported candidate answers its own type";
is await(Promise.kept(42)), 42, "a Promise still reaches the core await";
is await(start { 43 }), 43, "a started Promise too";
is inner-await(Promise.kept(44)), 44, "the module's own call reaches the core await";
is inner-await(Fut.new(v => 2)), "fut 2", "and its own candidate";
is sleep(Fut.new(v => 3)), "slept 3", "imported sleep candidate";
lives-ok { sleep(0) }, "core sleep still answers an Int";
