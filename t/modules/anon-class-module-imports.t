use Test;

# A method of an anonymous class a module builds reaches the module's
# imports, as a method of a named class does (#20519).

plan 3;

use lib 't/lib';
use AnonClassModuleImports::User;

is Maker.new.named('a'), 'log:a', 'a named class\'s method';
is Maker.new.make.run('b'), 'log:b', 'an anonymous class\'s method';
dies-ok { EVAL 'NoSuchPackage::line("c")' }, 'an unknown package still fails';
