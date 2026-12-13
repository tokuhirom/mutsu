use Test;

plan 6;

# Without a user proto, CORE's assignment candidates
# `(\SELF, Int:D \pos, Mu \assignee)` / `(\SELF, Any:D \pos, Mu \assignee)`
# take part in an element assignment's dispatch, and they outrank a user
# candidate with a capture or a slurpy (#21815).

my @log;
class B { method ASSIGN-POS($i, \v) { @log.push: "ASSIGN-POS $i" } }

{
    multi sub postcircumfix:<[ ]>(B:D \c, $pos, |cap) { @log.push: 'capture' }
    @log = ();
    B.new[1] = 5;
    is @log.join(','), 'ASSIGN-POS 1', 'a capture candidate loses to CORE, and runs no remap probe';
}

{
    multi sub postcircumfix:<[ ]>(B:D \c, Any:D $pos, |cap) { @log.push: 'capture' }
    @log = ();
    B.new[1] = 5;
    is @log.join(','), 'ASSIGN-POS 1', 'a typed index does not make a capture candidate win';
}

{
    multi sub postcircumfix:<[ ]>(B:D \c, $pos, *@rest) { @log.push: 'slurpy' }
    @log = ();
    B.new[1] = 5;
    is @log.join(','), 'ASSIGN-POS 1', 'a slurpy candidate loses to CORE';
}

{
    multi sub postcircumfix:<[ ]>(B:D \c, $pos) { @log.push: 'read' }
    @log = ();
    B.new[1] = 5;
    is @log.join(','), 'ASSIGN-POS 1', 'a two-argument candidate is not called for an assignment';
}

{
    multi sub postcircumfix:<[ ]>(B:D \c, $pos, \v) { @log.push: "plain $pos" }
    @log = ();
    B.new[1] = 5;
    is @log.join(','), 'plain 1', 'a candidate of plain positionals wins';
}

{
    multi sub postcircumfix:<[ ]>(B:D \c, $pos, $v, |cap) { @log.push: 'value and capture' }
    @log = ();
    B.new[1] = 5;
    is @log.join(','), 'ASSIGN-POS 1', 'a capture after the value still loses to CORE';
}
