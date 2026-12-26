use Test;

plan 5;

# In an EVAL, a type used before its `my class` is reported as declared too
# late, not as a missing routine (#24603).

try EVAL 'PDG.new; my class PDG { }';
isa-ok $!, X::Undeclared::Symbols, 'a my class declared later';
ok $!.post_types<PDG>:exists, '... is in post_types';
like $!.message, /'Illegally post-declared type'/, '... and in the message';

try EVAL 'class PDH { }; PDH.new; no-such-routine(1)';
ok $!.unk_routines<no-such-routine>:exists, 'a missing routine is still one';
nok $!.post_types, '... with no type beside it';
