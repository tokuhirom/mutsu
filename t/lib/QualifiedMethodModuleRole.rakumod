# A class that calls its role's method qualified by the role's short name
# (Getopt::Advance's `self.Option::set-value`, #20509).
unit module QualifiedMethodModuleRole;

role Opt { method sv($v) { "role:$v" } }
class Opt::Str does Opt { method sv($v) { 'str>' ~ self.Opt::sv($v) } }
class Other { method sv($v) { self.Opt::sv($v) } }

sub make-str() is export { Opt::Str.new }
sub make-other() is export { Other.new }
