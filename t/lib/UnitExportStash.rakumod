sub some(Str $x) is export { "V$x" }
sub other is export(:extra) { 'other' }
sub EXPORT(*@names) {
    my %default := UNIT::<EXPORT>.WHO<DEFAULT>.WHO;
    my %extra := EXPORT.WHO<extra>.WHO;
    Map.new: '&some' => %default<&some>, '&renamed' => %extra<&other>,
        '&direct' => &UNIT::EXPORT::DEFAULT::some;
}
