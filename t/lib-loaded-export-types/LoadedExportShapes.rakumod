# Fixture of t/modules/import-export/use-param-types-read-loaded-exports.t (#13441).
unit module LoadedExportShapes;
enum Hue is export <Red Green>;
constant Size is export = Int;
class Plain is export { }
class Tagged is export(:extra) { }
class Internal { }
my package EXPORT::DEFAULT {
    BEGIN { OUR::<Computed> := Str; }
}
