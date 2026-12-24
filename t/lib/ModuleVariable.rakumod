unit module ModuleVariable;
our $file = $?MODULE.^name;
class In is export {
    our $body = $?MODULE.^name;
    method m { $?MODULE.^name ~ " " ~ $?PACKAGE.^name }
}
sub from-sub is export { $?MODULE.^name }
sub infix:<joined>($a, $b) is export { "$a-$b" }
