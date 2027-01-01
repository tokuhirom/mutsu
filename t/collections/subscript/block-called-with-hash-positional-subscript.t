use Test;

# A positional subscript of a Hash that a block was called with (#26101)

plan 32;

my @out;
sub out(|c) { @out.push(c.list.map(*.gist).join); Nil }

{
    @out = ();
    my %g = a=>1; my &f = { $_[0] }; out f(%g).raku;
    is @out.join('~'), '{:a(1)}', 'my %g = a=>1; my &f = { $_[0] }; say f(%g).raku';
}

{
    @out = ();
    my %h = a=>1; out %h[0], %h[*-1], %h[*];
    is @out.join('~'), '{a => 1}{a => 1}(a => 1)', 'my %h = a=>1; say %h[0], %h[*-1], %h[*]';
}

{
    @out = ();
    my $s = set(1); out ({ $_[0] })($s).raku;
    is @out.join('~'), 'Set.new(1)', 'my $s = set(1); say ({ $_[0] })($s).raku';
}

{
    @out = ();
    my $s = 5; out ({ $_[0] })($s).raku;
    is @out.join('~'), '5', 'my $s = 5; say ({ $_[0] })($s).raku';
}

{
    @out = ();
    my $s = "ab"; out ({ $_[1] // 4 })($s);
    is @out.join('~'), '4', 'my $s = "ab"; say ({ $_[1] // 4 })($s)';
}

{
    @out = ();
    my $p = a=>1; out ({ $_[0] })($p).raku;
    is @out.join('~'), ':a(1)', 'my $p = a=>1; say ({ $_[0] })($p).raku';
}

{
    @out = ();
    my %h=a=>1; out %h.map({ $_[0] }).raku;
    is @out.join('~'), '(:a(1),).Seq', 'my %h=a=>1; say %h.map({ $_[0] }).raku';
}

{
    @out = ();
    my %h=a=>1; for (%h,) { out $_[0].raku };
    is @out.join('~'), '{:a(1)}', 'my %h=a=>1; for (%h,) { say $_[0].raku }';
}

{
    @out = ();
    my %h=a=>1; out ({ .[0] })(%h).raku;
    is @out.join('~'), '{:a(1)}', 'my %h=a=>1; say ({ .[0] })(%h).raku';
}

{
    @out = ();
    my %h=a=>1; out ({ $_[0,1] })(%h).raku;
    is @out.join('~'), '({:a(1)}, Failure.new(exception => X::OutOfRange.new(what => "Index", got => 1, range => "0..0", comment => Any), backtrace => Backtrace.new))', 'my %h=a=>1; say ({ $_[0,1] })(%h).raku';
}

{
    @out = ();
    my %h=a=>1; out ({ $_[0]:exists })(%h).raku;
    is @out.join('~'), 'Bool::True', 'my %h=a=>1; say ({ $_[0]:exists })(%h).raku';
}

{
    @out = ();
    my %h=a=>1; out ({ $_[*] })(%h).raku;
    is @out.join('~'), '(:a(1),)', 'my %h=a=>1; say ({ $_[*] })(%h).raku';
}

{
    @out = ();
    my %h=a=>1; out ({ $_[0;0] })(%h).raku;
    is @out.join('~'), '{:a(1)}', 'my %h=a=>1; say ({ $_[0;0] })(%h).raku';
}

{
    @out = ();
    my %h=a=>1; (%h,).map({ out $_[0].raku; 1 }).sink;
    is @out.join('~'), '{:a(1)}', 'my %h=a=>1; (%h,).map({ say $_[0].raku; 1 }).sink';
}

{
    @out = ();
    my %h=a=>1; out (%h,).first({ $_[0] ~~ Hash }).raku;
    is @out.join('~'), '{:a(1)}', 'my %h=a=>1; say (%h,).first({ $_[0] ~~ Hash }).raku';
}

{
    @out = ();
    my %h=a=>1; out (%h,%h).grep({ $_[0]:exists }).elems;
    is @out.join('~'), '2', 'my %h=a=>1; say (%h,%h).grep({ $_[0]:exists }).elems';
}

{
    @out = ();
    my class C { has $.v }; my $c = C.new(v=>1); out ({ $_[0].v })($c);
    is @out.join('~'), '1', 'my class C { has $.v }; my $c = C.new(v=>1); say ({ $_[0].v })($c)';
}

{
    @out = ();
    my $b = bag(1,1); out ({ $_[0] })($b).raku;
    is @out.join('~'), '(1=>2).Bag', 'my $b = bag(1,1); say ({ $_[0] })($b).raku';
}

{
    @out = ();
    my $m = Map.new("a",1); out ({ $_[0] })($m).raku;
    is @out.join('~'), '$(Map.new((:a(1))))', 'my $m = Map.new("a",1); say ({ $_[0] })($m).raku';
}

{
    @out = ();
    my %g=a=>1; my &f = { $_[1] }; out f(%g).^name;
    is @out.join('~'), 'Failure', 'my %g=a=>1; my &f = { $_[1] }; say f(%g).^name';
}

{
    @out = ();
    my %g=a=>1; my &f = { .[0]<a> }; my $r := f(%g); $r = 5; out %g;
    is @out.join('~'), '{a => 5}', 'my %g=a=>1; my &f = { .[0]<a> }; my $r := f(%g); $r = 5; say %g';
}

{
    @out = ();
    my %g=a=>1; my &f = { $_[0][0] }; out f(%g).raku;
    is @out.join('~'), '{:a(1)}', 'my %g=a=>1; my &f = { $_[0][0] }; say f(%g).raku';
}

{
    @out = ();
    my %g=a=>[1,2]; my &f = { $_<a>[0] }; my $r := f(%g); $r = 5; out %g;
    is @out.join('~'), '{a => [5 2]}', 'my %g=a=>[1,2]; my &f = { $_<a>[0] }; my $r := f(%g); $r = 5; say %g';
}

{
    @out = ();
    my %g=a=>{b=>1}; my &f = { $_<a>[0] }; out f(%g);
    is @out.join('~'), '{b => 1}', 'my %g=a=>{b=>1}; my &f = { $_<a>[0] }; say f(%g)';
}

{
    @out = ();
    my &f = { $_[0] }; my $x; my $r := f($x); $r = 5; out $x.raku;
    is @out.join('~'), '$[5]', 'my &f = { $_[0] }; my $x; my $r := f($x); $r = 5; say $x.raku';
}

{
    @out = ();
    my %g=a=>1; sub f(%h) { %h[0] }; out f(%g); my $r = f(%g); $r<b> = 1; out %g.elems;
    is @out.join('~'), '{a => 1}~2', 'my %g=a=>1; sub f(%h) { %h[0] }; say f(%g); my $r = f(%g); $r<b> = 1; say %g.elems';
}

{
    @out = ();
    my %g=a=>1; sub f(%h) is raw { %h[0] }; f(%g)<b> = 2; out %g.elems;
    is @out.join('~'), '2', 'my %g=a=>1; sub f(%h) is raw { %h[0] }; f(%g)<b> = 2; say %g.elems';
}

{
    @out = ();
    my %g=a=>1; my &f = { $_[*-1] }; out f(%g).raku;
    is @out.join('~'), '{:a(1)}', 'my %g=a=>1; my &f = { $_[*-1] }; say f(%g).raku';
}

{
    @out = ();
    my %g=a=>1; my &f = { $_[0] }; out [f(%g)].raku, (f(%g),).raku;
    is @out.join('~'), '[:a(1)]({:a(1)},)', 'my %g=a=>1; my &f = { $_[0] }; say [f(%g)].raku, (f(%g),).raku';
}

{
    @out = ();
    my %g=a=>1; my class A { has %.h; method m { %!h[0] } }; out A.new(h=>%g).m;
    is @out.join('~'), '{a => 1}', 'my %g=a=>1; my class A { has %.h; method m { %!h[0] } }; say A.new(h=>%g).m';
}

{
    @out = ();
    my $m = Map.new("a",1); my &f = { $_[0] }; out f($m);
    is @out.join('~'), 'Map.new((a => 1))', 'my $m = Map.new("a",1); my &f = { $_[0] }; say f($m)';
}

{
    @out = ();
    my $m = :{1=>2}; my &f = { $_[0] }; out f($m);
    is @out.join('~'), '{1 => 2}', 'my $m = :{1=>2}; my &f = { $_[0] }; say f($m)';
}
