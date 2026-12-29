unit module Fam::Command;
proto sub MAIN(|) is export(:MAIN) {*}
multi sub MAIN(Str $a = 'x', Bool :q($quiet) = False) { say "main $a" }
sub tool is export { 'tool' }
