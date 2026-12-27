# What a `use` of a module installs in the importer's scope; read by
# t/modules/import-export/use-installs-names-of-its-scope.t.
enum InstalledColor <installed-red installed-blue>;
subset InstalledSubset of Int;
constant InstalledConstant = 3;
role InstalledRole { }
grammar InstalledGrammar { }
package InstalledPackage { our $x; }
my class HiddenClass { }
my class ExportedClass is export { }
class Installed::Nested is export { }
module InstalledModule { class Inside { } }
