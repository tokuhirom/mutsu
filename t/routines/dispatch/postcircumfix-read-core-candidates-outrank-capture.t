use Test;

plan 9;

# Without a user proto, CORE's read candidates `(\SELF, Int:D \pos)` /
# `(\SELF, Any:D \pos)` take part in an element read's dispatch. A user
# candidate with a capture or a slurpy positional is the less specific of a
# tied pair, so it keeps the read only when it is narrower than CORE's
# candidate on the invocant and at least as narrow on the subscript (#21928).

my @log;
class B { method AT-POS($i) { @log.push: "AT-POS $i"; 1 } }

{
    multi sub postcircumfix:<[ ]>(B:D \c, $pos, |cap) { @log.push: 'capture' }
    @log = ();
    B.new[1];
    is @log.join(','), 'AT-POS 1', 'a capture candidate loses an Int read to CORE';
    @log = ();
    B.new['a'];
    is @log.join(','), 'capture', 'it is narrower than CORE for a Str subscript';
}

{
    multi sub postcircumfix:<[ ]>(B:D \c, $pos, *@rest) { @log.push: 'slurpy' }
    @log = ();
    B.new[1];
    is @log.join(','), 'AT-POS 1', 'a slurpy candidate loses an Int read to CORE';
}

{
    multi sub postcircumfix:<[ ]>(B:D \c, Int:D $pos, |cap) { @log.push: 'typed' }
    @log = ();
    B.new[1];
    is @log.join(','), 'typed', 'an Int:D subscript makes a capture candidate narrower than CORE';
}

{
    multi sub postcircumfix:<[ ]>(B:D \c, |cap) { @log.push: 'capture-only' }
    @log = ();
    B.new[1];
    is @log.join(','), 'AT-POS 1', 'a candidate with no subscript parameter loses to CORE';
}

{
    multi sub postcircumfix:<[ ]>(B:D \c, $pos, *%named) { @log.push: 'named' }
    @log = ();
    B.new[1];
    is @log.join(','), 'named', 'a slurpy hash does not make a candidate lose';
}

{
    multi sub postcircumfix:<[ ]>(B:D \c, $pos) { @log.push: 'plain' }
    @log = ();
    B.new[1];
    is @log.join(','), 'plain', 'a two-argument candidate keeps the read';
}

{
    multi sub postcircumfix:<[ ]>(B:D \c, $pos, $extra?, *@rest) { @log.push: 'optional' }
    @log = ();
    B.new[1];
    is @log.join(','), 'optional', 'an optional positional before the slurpy keeps the read';
}

{
    proto sub postcircumfix:<[ ]>($, |) {*}
    multi sub postcircumfix:<[ ]>(B:D \c, $pos, |cap) { @log.push: 'own-family' }
    @log = ();
    B.new[1];
    is @log.join(','), 'own-family', 'a user proto keeps CORE out of the family';
}
