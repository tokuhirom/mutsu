unit module InnerTypesBesideImports;

# Types and constants whose names the importer declares again in an inner scope.
role Shape is export { method area { ... } }
enum Dir is export <N E S W>;
enum Way is export <U D>;
enum Axis is export <X Y>;
subset Pos of Int is export where * > 0;
class Plain is export { method z { 'imported' } }
constant LIMIT is export = 42;
