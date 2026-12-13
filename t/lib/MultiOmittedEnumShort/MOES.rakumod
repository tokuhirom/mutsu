unit module MOES;
use MOES::Level;
proto filter(| --> Str) is export { * }
multi sub filter(Str :$name, Level :$level --> Str:D) { $level.^name }
multi sub filter(Str :$name, Level :$level, Bool:D :$create! where *.so --> Str:D) { $level.^name }
sub plain(Level :$level) is export { $level.^name }
