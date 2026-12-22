unit module PackageMultiNames;

multi sub pikk(Int:D $a) { "module $a" }
multi sub pikk(Str:D $a) { "module-str $a" }

sub call-int is export { pikk(1) }
sub call-str is export { pikk("s") }
sub call-any($a) is export { my $r = try pikk($a); $r // "none" }
sub call-map is export { (1, 2).map({ pikk($_) }).join(",") }
sub family is export { &pikk }
class Caller is export { method m { pikk(2) } }

multi sub shared(Int:D $a) is export { "module-shared $a" }
sub call-shared($a) is export { shared($a) }

multi sub infix:<pmn>($a, $b) { "module-op" }
sub call-op is export { 1 pmn 2 }

package Inner {
    multi sub deep(Int:D $a) { "inner $a" }
    our sub call-deep { deep(3) }
}
sub call-inner is export { Inner::call-deep() }

multi sub protoed(Int:D $a) { "module-protoed $a" }
sub call-protoed is export { protoed(1) }

multi sub plain(Int:D $a) { "module-plain $a" }
sub call-plain is export { plain(1) }
