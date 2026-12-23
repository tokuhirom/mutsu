use Test;

# rakudo 2026.11 is the reference (#23143).

plan 13;

# --- subscripts of a variable in a double-quoted regex literal
{
    my $a = { m => { k => 5 }, n => 5, l => [1, 2] };
    my %h = m => 5;
    my $s = 'x';
    my $f = { txt => 't' };
    ok '5 b' ~~ /^ "$a.<m><k> b" $/, '"$a.<m><k> b"';
    ok '5 b' ~~ /^ "$a<m><k> b" $/, '"$a<m><k> b"';
    ok '5 b' ~~ /^ "$a<n> b" $/, '"$a<n> b"';
    ok '5 b' ~~ /^ "$a.<n> b" $/, '"$a.<n> b"';
    ok '2 b' ~~ /^ "$a.<l>[1] b" $/, '"$a.<l>[1] b"';
    ok '2 b' ~~ /^ "$a<l>.[1] b" $/, '"$a<l>.[1] b"';
    ok '5 b' ~~ /^ "$a{'n'} b" $/, "\"\$a\{'n'\} b\"";
    ok '5 b' ~~ /^ "%h<m> b" $/, '"%h<m> b"';
    ok 'X' ~~ /^ "$s.uc()" $/, 'a call';
    ok 'X' ~~ /^ "$s.uc.[0]" $/, 'a dotted subscript after a bare method';
    ok 'x.uc[0]' ~~ /^ "$s.uc[0]" $/, 'an undotted one is text';
    ok 'x.uc' ~~ /^ "$s.uc" $/, 'a bare method is text';
    ok 'x. b' ~~ /^ "$s. b" $/, 'and so is a full stop';
}
