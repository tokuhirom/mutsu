use v6;
use Test;

# The metaobject of a package, a module or a subset lacks the metamethods of a
# class, and a package cannot be instantiated (#24658).

plan 12;

module M { }
package P { }
subset S of Int;
class C { }

throws-like { M.^methods },    X::Method::NotFound, 'module .^methods';
throws-like { P.^methods },    X::Method::NotFound, 'package .^methods';
throws-like { S.^methods },    X::Method::NotFound, 'subset .^methods';
throws-like { M.^mro },        X::Method::NotFound, 'module .^mro';
throws-like { P.^ver },        X::Method::NotFound, 'package .^ver';
throws-like { M.new },         Exception, 'module .new';
throws-like { P.new },         Exception, 'package .new';
ok C.^methods.elems >= 0 && C.^mro.elems == 3, 'a class has them';
isa-ok C.new, C, 'and can be instantiated';
is M.^name, 'M', 'a module has a name';
throws-like { M.zork }, X::Method::NotFound,
    message => "No such method 'zork' for invocant of type 'M'",
    'no suggestion for a method of a module';

{
    sub d(|cap(Int, Str)) { 1 }
    my &f = &d;
    throws-like { f(1) }, Exception,
        message => /'expected 2 arguments but got 1 in sub-signature or parameter cap'/,
        'the parts of a capture are bound at run time';
}
