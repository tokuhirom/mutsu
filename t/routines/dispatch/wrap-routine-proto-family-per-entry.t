use Test;

plan 5;

# A proto a routine declares is cloned with each entry of the routine, so a
# run-time .wrap of its family stays on that entry (#20889). An implicit
# proto's family is one per declaration (see
# wrap-scope-derived-multi-family.t).

sub t1 { proto sub m(|) {*}; multi sub m(Int) { 'i' }; &m.wrap(-> |c { 'W' ~ callsame }); m(1) }
is t1() ~ t1(), 'WiWi', 'each entry wraps its own proto';

sub t2($n) {
    proto sub m(|) { 'P' ~ {*} }
    multi sub m(Int) { 'i' }
    &m.wrap(-> |c { 'W' ~ callsame }) if $n;
    m(1)
}
is t2(1) ~ t2(0) ~ t2(1), 'WPiPiWPi', 'a proto with a body: the next entry starts unwrapped';

sub t3 {
    proto sub m(|) {*}
    multi sub m(Int) { 'i' }
    &m.wrap(-> |c { 'W' ~ callsame }) unless state $done++;
    { multi sub m(Str) { 's' }; m('x') ~ m(1) }
}
is t3() ~ t3(), 'sisi', 'a family a nested block derives is not the wrapped proto';

sub t4 { proto sub m(|) {*}; multi sub m(Int) { 'i' }; my $w = &m; $w.wrap(-> |c { 'W' ~ callsame }); $w(1) ~ m(2) }
is t4() ~ t4(), 'WiWiWiWi', 'the value and a by-name call see the same wrap';

sub t5 { multi sub n(Int) { 'i' }; &n.wrap(-> |c { 'W' ~ callsame }); n(1) }
is t5() ~ t5(), 'WiWWi', 'an implicit proto keeps one family per declaration';
