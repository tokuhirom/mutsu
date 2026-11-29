use nqp;

# Fixture for t/vm/codegen/adr0112-trir-copy-loops.t: the loops the TRIR
# peephole pass runs as one op (`peephole_copy_loop.rs`), each called twice
# (a TRIR bug gives a right first answer and a wrong later one).

# JSON::Fast's `unjsonify-string` shape: shift a codepoint, test it against
# constants, push it, loop while the source is not empty. A backslash leaves
# the copy path for the escape arm, a tab for the error arm, and both come
# back into the loop. `ShiftCopyRun`.
my $escapees := nqp::list_i;
nqp::bindpos_i($escapees, 110, 10);  # \n
nqp::bindpos_i($escapees, 116, 9);   # \t
nqp::bindpos_i($escapees, 92, 92);   # \\

sub unescape(Uni:D \codes) {
    my $out := nqp::create(Uni);
    my int $tabs = 0;
    nqp::while(
      nqp::elems(codes),
      nqp::if(
        nqp::iseq_i((my uint32 $o = nqp::shift_i(codes)), 92),
        nqp::push_i($out, nqp::atpos_i($escapees, nqp::shift_i(codes))),
        nqp::if(
          nqp::iseq_i($o, 9) || nqp::iseq_i($o, 7),
          ($tabs = nqp::add_i($tabs, 1)),
          nqp::push_i($out, $o)
        )
      )
    );
    nqp::strfromcodes($out).raku ~ " tabs=$tabs left=" ~ nqp::elems(codes)
}

sub codes-of(Str $s) {
    nqp::strtocodes($s, nqp::const::NORMALIZE_NFD, nqp::create(NFD))
}

# The same loop over a native int list (not a `Uni`): the per-codepoint form.
sub unescape-list() {
    my $codes := nqp::list_i(1, 2, 92, 3, 4, 92, 5);
    my $out := nqp::create(Uni);
    nqp::while(
      nqp::elems($codes),
      nqp::if(
        nqp::iseq_i((my int $o = nqp::shift_i($codes)), 92),
        nqp::push_i($out, nqp::shift_i($codes) + 1000),
        nqp::push_i($out, $o)
      )
    );
    nqp::strfromcodes($out) ~ ' left=' ~ nqp::elems($codes)
}

# A sized signed native wraps each codepoint, so no whole-run copy.
sub wrap-copy() {
    my $codes := nqp::list_i(1, 300, 5, 261, 2);
    my $out := nqp::create(Uni);
    nqp::while(
      nqp::elems($codes),
      nqp::if(
        nqp::iseq_i((my int8 $o = nqp::shift_i($codes)), 5),
        nqp::null(),
        nqp::push_i($out, $o)
      )
    );
    nqp::strfromcodes($out)
}

# JSON::Fast's `nom-ws` shape: advance a caller's `int $pos is rw` while a
# table says the codepoint there is whitespace. `ScanAtPosIRef`.
my $ws := nqp::list_i;
nqp::bindpos_i($ws, 9, 1);
nqp::bindpos_i($ws, 10, 1);
nqp::bindpos_i($ws, 32, 1);
nqp::push_i($ws, 0);  # allow for -1 as value

sub skip-ws(str $text, int $pos is rw --> Nil) {
    nqp::while(
      nqp::atpos_i($ws, nqp::ordat($text, $pos)),
      ($pos = nqp::add_i($pos, 1))
    );
}

sub words(str $text) {
    my int $pos = 0;
    my @found;
    nqp::while(
      nqp::islt_i($pos, nqp::chars($text)),
      nqp::stmts(
        skip-ws($text, $pos),
        (my int $start = $pos),
        nqp::while(
          nqp::islt_i($pos, nqp::chars($text))
            && nqp::isfalse(nqp::atpos_i($ws, nqp::ordat($text, $pos))),
          ($pos = nqp::add_i($pos, 1))
        ),
        nqp::if(nqp::isgt_i($pos, $start), @found.push(nqp::substr($text, $start, $pos - $start)))
      )
    );
    @found.join('|') ~ " end=$pos"
}

my $long = ('abcdefghij' x 13) ~ '\\n' ~ ('xyz' x 30);

for ^2 {
    say 'plain => ', unescape(codes-of('lib/Mod/N1.rakumod'));
    say 'escapes => ', unescape(codes-of('\\na\\tb\\\\c\\n'));
    say 'tabs => ', unescape(codes-of("a\tb\x[7]c\t"));
    say 'empty => ', unescape(codes-of(''));
    say 'long => ', unescape(codes-of($long)).chars;
    say 'non-ascii => ', unescape(codes-of("élan\\nü\tñ"));
    say 'list => ', unescape-list().ords.join(',');
    say 'wrap => ', wrap-copy().ords.join(',');
    say 'words => ', words("  foo\tbar\n baz  ");
    say 'no-ws => ', words('x');
    say 'all-ws => ', words(" \n\t ");
}
