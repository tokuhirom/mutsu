use Test;

# A nested BEGIN that wraps a routine of its scope runs at parse time: the
# wrap lands in the declaration's static prototype, and each entry of the
# scope registers the routine from it (ADR-20879 R1).

plan 6;

sub outer($n) {
    sub inner { "i$n" }
    BEGIN &inner.wrap(-> |c { '<' ~ callsame() ~ '>' });
    inner()
}
is outer(1) ~ outer(2), '<i1><i2>', 'each entry of the scope gets the wrapped routine';

sub twice($tag) {
    sub tw { 't' }
    BEGIN &tw.wrap(-> |c { 'b' ~ callsame() });
    &tw.wrap(-> |c { 'r' ~ callsame() }) if $tag eq 'wrap';
    tw()
}
is twice('wrap') ~ ' ' ~ twice('plain'), 'rbt bt', 'a run-time wrap stays on the clone it was made on';

sub stacked {
    sub st { 's' }
    BEGIN &st.wrap(-> |c { '1' ~ callsame() });
    BEGIN &st.wrap(-> |c { '2' ~ callsame() });
    st()
}
is stacked(), '21s', 'a second BEGIN wraps the routine the first one wrapped';

sub as-value {
    sub av { 'a' }
    BEGIN &av.wrap(-> |c { 'V' ~ callsame() });
    my &c = &av;
    c()
}
is as-value(), 'Va', 'the routine read as a value is the wrapped one';

sub reads-wrapped {
    sub rw-name { 'n' }
    BEGIN &rw-name.wrap(-> |c { 'w' ~ callsame() });
    &rw-name.is-wrapped
}
ok reads-wrapped(), 'the registered routine is wrapped';

my $ran;
sub with-handle {
    sub wh { 'h' }
    BEGIN { &wh.wrap(-> |c { 'x' ~ callsame() }); $ran = 'parse' }
    wh()
}
is $ran ~ ' ' ~ with-handle(), 'parse xh', 'the BEGIN ran at parse time';
