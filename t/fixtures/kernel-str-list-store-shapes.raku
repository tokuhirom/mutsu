# Shapes for t/control/loop-kernel-str-list-hash-store.t: `%h{$_} = $v` over
# a list of plain Strs, which a `Str` list loop kernel stores keyed by the
# item (vm_kernel_hash_item). Each line is `name=answer`; the test compares
# the transcript with kernels on, off and with the JIT off.

my @k = (^40).map({ "key$_" });
{
    # The topic as the key, an Int value.
    my %h;
    %h{$_} = 1 for @k;
    say "topic-int=", %h.elems, ",", %h<key0>, ",", %h<key39>, ",", %h.values.sum;
}
{
    # A named parameter as the key, a Num value.
    my %h;
    for @k -> $w { %h{$w} = 0.5e0 }
    say "param-num=", %h.elems, ",", %h<key7>, ",", %h<key7>.^name;
}
{
    # Present entries are overwritten, new ones added; repeated keys.
    my %h = key3 => 'old', other => 9;
    %h{$_} = 2 for (|@k, |@k);
    say "overwrite=", %h.elems, ",", %h<key3>, ",", %h<other>;
}
{
    # A `:=`-bound element: its store writes through the bound variable, so
    # that iteration reruns generically.
    my $bound = 0;
    my %h;
    %h<key20> := $bound;
    %h{$_} = 5 for @k;
    say "bound=", $bound, ",", %h<key20>, ",", %h<key21>, ",", %h.elems;
}
{
    # A value computed per iteration from a carried Int.
    my %h;
    my $i = 0;
    for @k { %h{$_} = $i; $i = $i + 3 }
    say "carried=", %h<key0>, ",", %h<key39>, ",", $i;
}
{
    # A typed hash checks each value; a default answers an absent key.
    my Int %t;
    %t{$_} = 4 for @k;
    my %d is default(-1);
    %d{$_} = 6 for @k;
    say "typed-default=", %t.values.sum, ",", %d<key1>, ",", %d<nope>;
}
{
    # A non-Str item among the Strs: the whole loop stays generic.
    my %h;
    %h{$_} = 1 for (|@k, 7);
    say "mixed=", %h.elems, ",", %h<7>;
}
{
    # The loop variable and the hash are untouched outside the loop.
    my $_outer = 'outer';
    my %h;
    for @k -> $_outer { %h{$_outer} = 1 }
    say "outer=", $_outer, ",", %h.elems;
}
{
    # The body grows the array it iterates in place: the loop sees the new
    # tail, so a region that can change an array never runs as a kernel.
    my @w = @k[^20];
    my %h;
    for @w { %h{$_} = 1; @w.push("tail") if @w.elems < 30 }
    say "live-push=", @w.elems, ",", %h.elems, ",", %h<tail>;
}
{
    # Each item of a live array read in place; the array is unchanged.
    my @w = @k;
    my %h;
    for @w { %h{$_} = %h.elems }
    say "live-read=", @w.elems, ",", %h.elems, ",", @w[39];
}
