# Fixture for t/modules/import-export/cu-read-before-later-slang-use.t
# (#20118): a `sub EXPORT` that reads the importer's `$*CU` and pushes a CHECK
# phaser onto it, as Qwiratry's `Aggregate::Driver` installs its body rewrite.
use nqp;

my $cu-defined = False;
my $check-ran = False;

sub cu-at-export() is export { $cu-defined }
sub check-ran() is export { $check-ran }

sub EXPORT(|) {
    if $*CU.defined && nqp::istype($*CU, RakuAST::CompUnit) {
        $cu-defined = True;
        my $phasers := nqp::getattr($*CU, RakuAST::CompUnit, '$!check-phasers');
        nqp::push($phasers, { $check-ran = True });
    }
    Map.new(
        '&cu-at-export' => &cu-at-export,
        '&check-ran'    => &check-ran,
    )
}
