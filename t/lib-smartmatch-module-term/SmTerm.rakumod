unit module SmTerm;
use NativeCall;

class Local { }
class Fussy { method ACCEPTS($x) { $x eq 'yes' } }

sub kind($v) is export {
    $v ~~ CArray[num64] ?? 'num64'
        !! $v ~~ CArray[int32] ?? 'int32'
        !! $v ~~ CArray ?? 'carray'
        !! $v ~~ Local ?? 'local'
        !! $v ~~ Positional:D ?? 'positional'
        !! 'other'
}

sub fussy($v) is export { $v ~~ Fussy }

sub make-num64() is export { my $c = CArray[num64].new; $c[0] = 1e0; $c }
sub make-int32() is export { my $c = CArray[int32].new; $c[0] = 1; $c }
sub make-local() is export { Local.new }
