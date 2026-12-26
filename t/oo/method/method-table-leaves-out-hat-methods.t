use v6;
use Test;

# A metamethod (`method ^foo`) belongs to the HOW: the type answers `.^foo`
# but does not list it among its own methods.

plan 14;

class A {
    method ^foo($a) { "meta" }
    method bar() { 1 }
}
class B is A { }

is A.^foo, 'meta', 'the metamethod is called on the type';
is A.new.^foo, 'meta', 'and on an instance';

nok A.^methods(:local).map(*.name).grep('^foo'), '.^methods(:local) hides it';
nok A.^methods.map(*.name).grep('^foo'), '.^methods hides it';
nok B.^methods.map(*.name).grep('^foo'), '.^methods of a subclass hides it';
ok A.^methods.map(*.name).grep('bar'), 'an ordinary method is listed';
nok A.^method_table<^foo>:exists, '.^method_table hides it';
ok A.^method_table<bar>:exists, '.^method_table has an ordinary method';

is A.^can('^foo').elems, 0, '.^can does not find it by its written name';
is A.^can('foo').elems, 0, 'nor by its bare name';
is A.^can('bar').elems, 1, '.^can finds an ordinary method';
nok A.^lookup('^foo').defined, '.^lookup does not find it';
nok A.^find_method('^foo').defined, '.^find_method does not find it';

try A.new.foo;
unlike $!.message, / '^foo' /, 'a missing method does not suggest it';
