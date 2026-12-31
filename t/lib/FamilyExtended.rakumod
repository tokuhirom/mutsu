unit module FamilyExtended;
use FamilyPart;
multi part(Int $n) is export { "i" }
multi named-part(Int $n, :$x!) is export { "i$x" }
