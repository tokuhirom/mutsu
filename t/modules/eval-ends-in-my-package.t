use Test;

# The value of a unit that ends in a `my package` or `my module` is that very
# package, with its own metaobject.

plan 6;

like EVAL('my package P { }').HOW.^name, /'PackageHOW' $/, 'my package';
like EVAL('my module P { }').HOW.^name, /'ModuleHOW' $/, 'my module';
like EVAL('our package EvalTail { }').HOW.^name, /'PackageHOW' $/, 'our package';
is EVAL('my package P { }').^name, 'P', 'the name';
throws-like { EVAL('my package P:ver<1.2>:auth<me> { }').^ver }, X::Method::NotFound,
    'a package has no version';
is EVAL('my module P:ver<1.2>:auth<me> { }').^ver, v1.2, 'a module has one';
