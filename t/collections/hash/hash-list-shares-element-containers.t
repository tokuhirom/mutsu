use Test;
plan 31;

# Any's list methods read a hash as its Pairs, and each Pair holds the
# element's own container (#25471).
sub follows($what, &make) {
    my %h = a => 1;
    my $pair := make(%h);
    %h<a> = 9;
    is $pair.value, 9, "$what follows the hash";
}
follows '.sort',          { .sort[0] };
follows '.sort(&by)',     { .sort(*.key)[0] };
follows 'sort',           { sort($_)[0] };
follows '.collate',       { .collate[0] };
follows '.reverse',       { .reverse[0] };
follows '.head',          { .head };
follows '.tail',          { .tail };
follows '.first',         { .first };
follows '.min',           { .min };
follows '.max(&by)',      { .max(*.value) };
follows '.pick',          { .pick };
follows '.roll',          { .roll };
follows '.unique',        { .unique[0] };
follows '.rotor',         { .rotor(1)[0][0] };
follows '.Seq',           { .Seq[0] };
follows '.Array',         { .Array[0] };
follows 'array assignment', { my @a = .self; @a[0] };
follows 'a slip',         { my @a = |$_; @a[0] };
follows '.append',        { my @a; @a.append($_<>); @a[0] };

{
    my %h = a => 1, b => 2;
    .value += 5 for %h.sort;
    is-deeply %h, {a => 6, b => 7}, 'a loop over .sort writes the elements';
    my Int %i = a => 1;
    throws-like { %i.sort[0].value = 'x' }, X::TypeCheck::Assignment, 'the element type holds';
    my %m is Map = a => 1;
    dies-ok { %m.sort[0].value = 2 }, 'a Map has no containers to write';
}

# A Hash built from such Pairs has containers of its own.
{
    my %h = a => 1;
    my $x = 4;
    for '.pairs.Hash'  => { %h.pairs.Hash },
        '.sort.Hash'   => { %h.sort.Hash },
        'Hash.new'     => { Hash.new(%h.pairs) },
        'Hash.new(%h)' => { Hash.new(%h) },
        '.push'        => { my %n; %n.push(%h.pairs); %n } {
        my $new := .value.();
        $new<a> = 5;
        is %h<a>, 1, "{.key} does not share the elements";
    }
}

# The keys of an object hash stay objects.
{
    my %h{Int} = 1 => 2;
    my @a;
    @a.append(%h);
    isa-ok @a[0].key, Int, '.append keeps the key';
    sub f(*@a) { @a[0].key }
    isa-ok f(%h), Int, 'a slurpy keeps the key';
    is set(%h).keys[0].key.^name, 'Int', 'set keeps the key';
    is bag(%h).keys[0].key.^name, 'Int', 'bag keeps the key';
}
