use Test;

plan 30;

sub run-fresh(Str $code --> Str) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    $proc.out.slurp(:close) ~ $proc.err.slurp(:close);
}

is run-fresh('my $x := set(1, 2); my @a = $x; say @a.elems'),
    "2\n", 'a first bind to Set flattens without an earlier marker';
is run-fresh('my $x := bag(1, 2); my @a = $x; say @a.elems'),
    "2\n", 'a first bind to Bag flattens';
is run-fresh('my $x := mix(1, 2); my @a = $x; say @a.elems'),
    "2\n", 'a first bind to Mix flattens';

my @source = 1, 2;

sub item-count($bind) {
    my $value;
    if $bind {
        $value := @source;
    } else {
        $value = @source;
    }
    my @result = $value;
    @result.elems;
}

is item-count(True), 2, 'a bound aggregate flattens';
is item-count(False), 1, 'a scalar-held aggregate stays one item';
is item-count(True), 2, 'a later call has its own binding state';

sub change-kind() {
    my $value;
    $value := @source;
    my @before = $value;
    my $item = @source;
    $value := $item;
    my @after = $value;
    @before.elems, @after.elems;
}

is-deeply [change-kind()], [2, 1], 'rebinding to a scalar clears the aggregate state';

my $value := @source;
{
    my $value = @source;
    my @inner = $value;
    is @inner.elems, 1, 'an inner declaration has its own itemization';
}
my @outer = $value;
is @outer.elems, 2, 'the outer binding survives the inner declaration';

sub make-reader() {
    my $captured := @source;
    return { my @copy = $captured; @copy.elems };
}
is make-reader()(), 2, 'a closure reads its captured binding state';

sub shadowing-parameter($value) {
    my @copy = $value;
    @copy.elems;
}
is shadowing-parameter(@source), 1, 'a parameter does not inherit a caller marker';

is item-count(False), 1, 'a following frame does not inherit a captured marker';

my %hash = a => 1, b => 2;
my $bound-hash := %hash;
my @hash-entries = $bound-hash;
is @hash-entries.elems, 2, 'a bound Hash flattens into its entries';
my $held-hash = %hash;
my @hash-item = $held-hash;
is @hash-item.elems, 1, 'a scalar-held Hash is one item';

my $bound-list := (1, 2, 3);
my @list-items = $bound-list;
is @list-items.elems, 3, 'a bound List flattens';
my $held-list = (1, 2, 3);
my @list-item = $held-list;
is @list-item.elems, 1, 'a scalar-held List stays one item';

my $bound-set := set(1, 2);
my @set-items = $bound-set;
is @set-items.elems, 2, 'a bound Set still uses the marker fallback';
my $held-set = set(1, 2);
my @set-item = $held-set;
is @set-item.elems, 1, 'a scalar-held Set remains one item';

my $bound-range := 1..3;
my @range-items = $bound-range;
is @range-items.elems, 3, 'a bound Range still uses the marker fallback';
my $held-range = 1..3;
my @range-item = $held-range;
is @range-item.elems, 1, 'a scalar-held Range remains one item';

sub hash-reader() {
    my $captured := %hash;
    return { my @copy = $captured; @copy.elems };
}
is hash-reader()(), 2, 'a captured Hash bind keeps the marker fallback';

our $shared := %hash;
my @shared-entries = $shared;
is @shared-entries.elems, 2, 'a package-scope bind keeps the marker fallback';

sub own-array-slot($bind) {
    my @local = 1, 2;
    if $bind {
        my $view := @local;
        my @copy = $view;
        return @copy.elems;
    }
    my $item = @local;
    my @copy = $item;
    @copy.elems;
}
is own-array-slot(True), 2, 'an own bound Array slot flattens';
is own-array-slot(False), 1, 'an own scalar-held Array slot itemizes';

sub own-hash-slot($bind) {
    my %local = a => 1, b => 2;
    if $bind {
        my $view := %local;
        my @copy = $view;
        return @copy.elems;
    }
    my $item = %local;
    my @copy = $item;
    @copy.elems;
}
is own-hash-slot(True), 2, 'an own bound Hash slot flattens';
is own-hash-slot(False), 1, 'an own scalar-held Hash slot itemizes';

sub direct-array-slot() {
    my @local = 1, 2;
    my $view := @local;
    my @copy = $view;
    @copy.elems;
}
is direct-array-slot(), 2, 'a direct local Array bind reads its slot tag';

sub direct-hash-slot() {
    my %local = a => 1, b => 2;
    my $view := %local;
    my @copy = $view;
    @copy.elems;
}
is direct-hash-slot(), 2, 'a direct local Hash bind reads its slot tag';

sub direct-held-array-slot() {
    my @local = 1, 2;
    my $item = @local;
    my @copy = $item;
    @copy.elems;
}
is direct-held-array-slot(), 1, 'a direct scalar-held Array stays itemized';

sub direct-held-hash-slot() {
    my %local = a => 1, b => 2;
    my $item = %local;
    my @copy = $item;
    @copy.elems;
}
is direct-held-hash-slot(), 1, 'a direct scalar-held Hash stays itemized';
