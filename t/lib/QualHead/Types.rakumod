unit module QualHead::Types;

# The first segment `QualHead` resolves to the package stub this module's own
# name created, so rakudo installs the class there: importers write
# `QualHead::Enum`, while its `.^name` keeps the module prefix.
class QualHead::Enum { method hi { 'enum' } }
class QualHead::Other { }
