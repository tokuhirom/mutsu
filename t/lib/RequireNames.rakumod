unit module RequireNames;
sub public is export { "public" }
sub private { "private" }
our sub ours { "ours" }
sub tagged is export(:extra) { "tagged" }
our $shown is export = 5;
our $hidden = 6;
class Shown is export { method name-of { "shown" } }
class Hidden { }
