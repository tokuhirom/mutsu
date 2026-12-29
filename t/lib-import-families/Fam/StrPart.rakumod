unit module Fam::StrPart;
constant ON-WINDOWS is export = $*DISTRO.is-win;
multi sub part(Str $s) is export { "str $s" }
