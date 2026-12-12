use nqp;

# The static-outer chain of a routine nested in this module, as names
# (t/modules/compunit/p6staticouter-precomp-warm-cache.t).
sub outer-routine() {
    sub inner-routine() { 1 }
    &inner-routine
}

sub static-outer-probe() is export {
    my $s := nqp::getattr(outer-routine(), Code, '$!do');
    my @names;
    while !nqp::isnull($s) && @names < 10 {
        @names.push: nqp::getcodename($s);
        $s := nqp::p6staticouter($s);
    }
    @names.join(',')
}
