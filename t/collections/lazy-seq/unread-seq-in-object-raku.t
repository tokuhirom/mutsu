use Test;

# The .raku of an object reads the Seqs its attributes hold.

plan 11;

my @out;
sub out(|c) { @out.push(c.list.map(*.gist).join); Nil }

{
    @out = ();
    my class C { has @.l }; my $o = C.new; my @a=1,2,3; $o.l.push(@a.map(* + 1)); out $o.gist;
    is @out.join('~'), 'C.new(l => [(2, 3, 4).Seq,])', 'my class C { has @.l }; my $o = C.new; my @a=1,2,3; $o.l.push(@a.map(* + 1)); say $o.gist';
}

{
    @out = ();
    my class C { has @.l }; my $o = C.new; my @a=1,2,3; $o.l.push(@a.map(* + 1)); out [$o].raku;
    is @out.join('~'), '[C.new(l => [(2, 3, 4).Seq,])]', 'my class C { has @.l }; my $o = C.new; my @a=1,2,3; $o.l.push(@a.map(* + 1)); say [$o].raku';
}

{
    @out = ();
    my class C { has %.h }; my $o = C.new; my @a=1,2,3; $o.h<k> = @a.map(* + 1); out $o.raku;
    is @out.join('~'), 'C.new(h => {:k($((2, 3, 4).Seq))})', 'my class C { has %.h }; my $o = C.new; my @a=1,2,3; $o.h<k> = @a.map(* + 1); say $o.raku';
}

{
    @out = ();
    my class C { has $.s }; my @a=1,2,3; my $o = C.new(s => [@a.map(* + 1),]); out $o.raku;
    is @out.join('~'), 'C.new(s => $[(2, 3, 4).Seq,])', 'my class C { has $.s }; my @a=1,2,3; my $o = C.new(s => [@a.map(* + 1),]); say $o.raku';
}

{
    @out = ();
    my class C { has $.s }; my @a=1,2,3; my $o = C.new(s => C.new(s => [@a.map(* + 1),])); out $o.raku;
    is @out.join('~'), 'C.new(s => C.new(s => $[(2, 3, 4).Seq,]))', 'my class C { has $.s }; my @a=1,2,3; my $o = C.new(s => C.new(s => [@a.map(* + 1),])); say $o.raku';
}

{
    @out = ();
    my class C { has $.s }; my @a=1,2,3; my $o = C.new(s => (k => @a.map(* + 1))); out $o.raku;
    is @out.join('~'), 'C.new(s => :k((2, 3, 4).Seq))', 'my class C { has $.s }; my @a=1,2,3; my $o = C.new(s => (k => @a.map(* + 1))); say $o.raku';
}

{
    @out = ();
    my class C { has $.s }; my $o = C.new(s => [(gather { take 1 }),]); out $o.raku;
    is @out.join('~'), 'C.new(s => $[(1,).Seq,])', 'my class C { has $.s }; my $o = C.new(s => [(gather { take 1 }),]); say $o.raku';
}

{
    @out = ();
    my class C { has $.s }; my $o = C.new(s => [(1,2,3).map(* + 1),]); out "$o.raku()"; out $o.s;
    is @out.join('~'), 'C.new(s => $[(2, 3, 4).Seq,])~[(2 3 4)]', 'my class C { has $.s }; my $o = C.new(s => [(1,2,3).map(* + 1),]); say "$o.raku()"; say $o.s';
}

{
    @out = ();
    my class C { has @.l is rw; has $.s is rw }; my $o = C.new; my @a=1,2,3; $o.l.push(@a.grep(* > 1)); out $o.raku;
    is @out.join('~'), 'C.new(l => [(2, 3).Seq,], s => Any)', 'my class C { has @.l is rw; has $.s is rw }; my $o = C.new; my @a=1,2,3; $o.l.push(@a.grep(* > 1)); ';
}

{
    @out = ();
    my class C { has @.l is rw; has $.s is rw }; my $o = C.new; my @a=1,2,3; $o.s = @a.grep(* > 1); out $o.raku; out $o.raku;
    is @out.join('~'), 'C.new(l => [], s => $((2, 3).Seq))~C.new(l => [], s => $((2, 3).Seq))', 'my class C { has @.l is rw; has $.s is rw }; my $o = C.new; my @a=1,2,3; $o.s = @a.grep(* > 1); say ';
}

{
    @out = ();
    my class C { has @.l is rw; has $.s is rw }; my $o = C.new; my @a=1,2,3; $o.l.push(@a.grep(* > 1)); out ($o,).map(*.raku).join;
    is @out.join('~'), 'C.new(l => [(2, 3).Seq,], s => Any)', 'my class C { has @.l is rw; has $.s is rw }; my $o = C.new; my @a=1,2,3; $o.l.push(@a.grep(* > 1)); ';
}
