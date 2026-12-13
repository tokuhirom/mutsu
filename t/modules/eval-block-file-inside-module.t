use v6;
use Test;
use lib 't/lib';
use EvalBlockFileFixture;

# Code compiled by an EVAL is its own compilation unit: its routines and
# blocks report the EVAL's file bare, without the " (Module)" suffix of the
# module the EVAL runs in (#21836). BDD::Behave keys its spec registry by
# `&block.file` of specs it loads with `EVAL $code, :$filename`.

plan 5;

is eval-here('-> { 1 }').file, 'EVAL_0', 'a block from an EVAL in a module reports EVAL_0';
is eval-here('-> { 1 }', :filename</x/spec.raku>).file, '/x/spec.raku',
    'with :filename it reports that name bare';
is eval-here('sub g { }; &g', :filename</x/spec.raku>).file, '/x/spec.raku',
    'so does a sub declared in the EVAL';
is eval-here('$?FILE', :filename</x/spec.raku>), '/x/spec.raku', '$?FILE agrees';
ok own-block().file.ends-with('(EvalBlockFileFixture)'),
    'a block of the module itself keeps the suffix';
