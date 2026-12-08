use Test;

# `self.Opt::sv(...)` in a method of `unit module M` names the role `M::Opt`
# (#20509).

plan 2;

use lib 't/lib';
use QualifiedMethodModuleRole;

is make-str().sv(1), 'str>role:1', 'the qualifier names the module\'s role';
throws-like { make-other().sv(2) }, Exception,
    message => /'not inherited or done by'/,
    'a class that does not do the role still refuses';
