unit module Fam::IntPart;
constant ON-WINDOWS is export = $*DISTRO.is-win;
multi sub part(Int $n) is export { "int $n" }
