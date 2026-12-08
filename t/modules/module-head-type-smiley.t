use Test;

# A type smiley on a type reached through a module's published compound-name
# head names that type (#20544).

plan 5;

use lib 't/lib';
use ModuleHeadSmiley::Opt;

is Opt.^name, 'ModuleHeadSmiley::Opt::Opt', 'the head names the module\'s role';
is (Opt:D).^name, 'ModuleHeadSmiley::Opt::Opt:D', 'and so does its :D form';
is (Opt:U).^name, 'ModuleHeadSmiley::Opt::Opt:U', 'and its :U form';
does-ok Opt::Boolean.new, Opt:D, 'does-ok in Test\'s scope matches the :D role';
is (Int:D).^name, 'Int:D', 'a core type keeps its own name';
