use Test;

# Properties read from the tables of the Unicode Character Database (#25048).
# The counts and values are Rakudo's.

plan 14;

sub counts($property, $range) {
    $range.map(*.uniprop($property)).Bag.sort(*.key).map({ "{.key}={.value}" }).join(' ')
}

is counts('jt', 0x600..0x8FF), 'C=5 D=252 R=112 T=1 U=398', 'Joining_Type';
is counts('Bidi_Class', 0x1F000..0x1F8FF), 'EN=11 L=614 ON=1679', 'Bidi_Class of symbols';
is counts('Bidi_Class', 0x10D00..0x10FFF), 'AL=97 AN=51 L=352 NSM=47 ON=10 R=211', 'Bidi_Class of right-to-left scripts';
is counts('vo', 0x2000..0x33FF), 'R=2717 Tr=31 Tu=144 U=2228', 'Vertical_Orientation';
is counts('Decomposition_Type', 0x2000..0x33FF), 'Canonical=110 Circle=234 Compat=595 Font=37 Fraction=17 Nobreak=3 None=3851 Square=206 Sub=32 Super=32 Vertical=2 Wide=1', 'Decomposition_Type';
is counts('jg', 0x860..0x8FF), 'AFRICAN FEH=1 AFRICAN NOON=1 AFRICAN QAF=2 AIN=2 ALEF=19 BEH=8 DAL=1 FEH=1 GAF=4 HAH=5 KAF=1 LAM=2 MALAYALAM BHA=1 MALAYALAM JA=1 MALAYALAM LLA=1 MALAYALAM LLLA=1 MALAYALAM NGA=1 MALAYALAM NNA=1 MALAYALAM NNNA=1 MALAYALAM NYA=1 MALAYALAM RA=1 MALAYALAM SSA=1 MALAYALAM TTA=1 MEEM=1 NOON=2 No_Joining_Group=82 QAF=2 REH=3 ROHINGYA YEH=1 SAD=1 STRAIGHT WAW=1 TAH=3 THIN YEH=1 VERTICAL TAIL=1 WAW=1 YEH=3', 'Joining_Group';

is 'a'.uniprop('Vertical_Orientation'), 'R', 'a letter is rotated in vertical text';
is '字'.uniprop('vo'), 'U', 'an ideograph is upright';
is '（'.uniprop('vo'), 'Tr', 'a bracket is transformed';
is "\x[378]".uniprop('bc'), 'L', 'an unassigned codepoint is L';
is 'é'.uniprop('dt'), 'Canonical', 'a canonical decomposition';
is '한'.uniprop('dt'), 'Canonical', '... of a Hangul syllable';
ok 'ب' ~~ /<:jt<D>>/, 'Joining_Type in a regex';
ok '字' ~~ /<:vo<U>>/, 'Vertical_Orientation in a regex';
