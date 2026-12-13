# A user class can inherit from Distribution::Path / Distribution::Hash, as
# CompUnit::Repository::Lib's `class Distribution::Lib is Distribution::Path`
# does (#21914).
use Test;

plan 9;

my $dir = $*TMPDIR.add('mutsu-dist-path-' ~ $*PID);
$dir.add('lib').mkdir;
$dir.add('META6.json').spurt('{"name":"Foo","version":"1.2","provides":{"Foo":"lib/Foo.rakumod"}}');
$dir.add('lib/Foo.rakumod').spurt("unit module Foo;\n");
LEAVE { .unlink for $dir.add('lib/Foo.rakumod'), $dir.add('META6.json'); .rmdir for $dir.add('lib'), $dir }

class MyDist is Distribution::Path {
    has $!seen;
    submethod TWEAK() { self.meta<ver> := Version.new(self.meta<version>) }
    method Str() { self.meta<name> ~ ':ver<' ~ self.meta<ver> ~ '>' }
}

my $d = MyDist.new($dir);
isa-ok $d, Distribution::Path, 'the subclass is a Distribution::Path';
is $d.^name, 'MyDist', 'and keeps its own name';
is $d.prefix, $dir, 'prefix comes from the parent constructor';
is $d.meta<name>, 'Foo', 'meta is read from META6.json';
is $d.meta-file, $dir.add('META6.json'), 'meta-file names the META6.json';
is ~$d, 'Foo:ver<1.2>', 'TWEAK and the subclass methods see the parent attributes';
ok $d.content('lib/Foo.rakumod').path.slurp.contains('unit module Foo'), 'content is inherited';
does-ok $d, Distribution, 'the subclass does Distribution';

class MyHash is Distribution::Hash { method name { self.meta<name> } }
is MyHash.new({ name => 'Bar' }, prefix => $dir).name, 'Bar', 'Distribution::Hash can be subclassed too';
