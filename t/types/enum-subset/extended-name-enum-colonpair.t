use Test;
use lib 't/lib-extended-name-enum';
use ExtNameEnum;

# A colon pair whose value is an enum value, `token d:sym(NAWS)`, names the
# rule by the value's Str: a Str enum value's string, an Int enum value's key
# (#20670). The enum may be declared here or imported.

plan 5;

enum E (A => "a");
enum F <X Y>;

class C { method m:sym(A) {}; method n:sym(Y) {} }
is-deeply C.^methods(:local)».name.sort.List, <POPULATE m:sym<a> n:sym<Y>>.List.sort.List,
    'local enum values name methods';

my @seen;
grammar G {
    proto token d {*}
    token d:sym(NAWS) { n }
    token d:sym(TWO) { t }
    token d:sym(A) { a }
    token d:sym(ECHO) { <sym> }
    token TOP { <d>+ }
}
class Act {
    method d:sym(NAWS)($/) { @seen.push('naws') }
    method d:sym(TWO)($/)  { @seen.push('two') }
    method d:sym(A)($/)    { @seen.push('a') }
}

ok G.parse('nta', :actions(Act)), 'imported and local enum values name proto candidates';
is-deeply @seen, ['naws', 'two', 'a'], 'the actions named the same way run';
is-deeply G.^methods(:local)».name.grep(/^'d:'/).sort.List, <d:sym<TWO> d:sym<a> d:sym<echo> d:sym<naws>>.sort.List,
    'the candidate names use the value Str';
ok G.parse('echo') && !G.parse('ECHO'), '<sym> matches the value Str, not the key';
