use Test;

# CORE's `trait_mod:<handles>(Attribute:D, $thunk)` called as a sub on an
# attribute built through the MOP, before the class is composed (ADT does this
# for each of its constructor attributes, #21244).

plan 7;

my $inner := Metamodel::ClassHOW.new_type(name => 'HDInner');
$inner.HOW.add_attribute($inner, Attribute.new(:name('$.v'), :type(Any), :has_accessor(1), :package($inner)));
$inner.HOW.add_attribute($inner, Attribute.new(:name('$.w'), :type(Any), :has_accessor(1), :package($inner)));
$inner.HOW.compose($inner);

{
    my $outer := Metamodel::ClassHOW.new_type(name => 'HDOuter');
    my $attr := Attribute.new(:name('$.in'), :type(Any), :has_accessor(1), :package($outer));
    $outer.HOW.add_attribute($outer, $attr);
    trait_mod:<handles>($attr, -> { <v w> });
    $outer.HOW.compose($outer);
    my $o = $outer.new(in => $inner.new(v => 42, w => 7));
    is $o.v, 42, 'a handled name forwards to the attribute';
    is $o.w, 7, 'every name of the thunk list is handled';
    is $o.in.v, 42, 'the attribute keeps its own accessor';
}

{
    # A hash element holding an array, as in ADT's `-> { %handlers{$name} }`,
    # mixed with a renaming Pair.
    my %handlers = HDRename => ['v'];
    my $outer := Metamodel::ClassHOW.new_type(name => 'HDRename');
    my $attr := Attribute.new(:name('$.in'), :type(Any), :has_accessor(1), :package($outer));
    $outer.HOW.add_attribute($outer, $attr);
    trait_mod:<handles>($attr, -> { (|%handlers<HDRename>, :value<w>) });
    $outer.HOW.compose($outer);
    my $o = $outer.new(in => $inner.new(v => 1, w => 2));
    is $o.v, 1, 'a hash element holding an array names the handled methods';
    is $o.value, 2, 'a Pair renames: exposed => target';
}

{
    my $outer := Metamodel::ClassHOW.new_type(name => 'HDPrivate');
    my $attr := Attribute.new(:name('$!in'), :type(Any), :has_accessor(0), :package($outer));
    $outer.HOW.add_attribute($outer, $attr);
    trait_mod:<handles>($attr, -> { 'v' });
    $outer.HOW.compose($outer);
    my $o = $outer.new;
    $attr.set_value($o, $inner.new(v => 'private'));
    is $o.v, 'private', 'a private attribute handles too';
}

{
    # A hash element pushed to holds an itemized array; it is still a
    # Positional whose elements are the handled names (ADT's `%handlers`).
    my %handlers;
    push %handlers<HDItem>, $_ for <v w>;
    my $outer := Metamodel::ClassHOW.new_type(name => 'HDItem');
    my $attr := Attribute.new(:name('$.in'), :type(Any), :has_accessor(1), :package($outer));
    $outer.HOW.add_attribute($outer, $attr);
    trait_mod:<handles>($attr, -> { %handlers<HDItem> });
    $outer.HOW.compose($outer);
    my $o = $outer.new(in => $inner.new(v => 3, w => 4));
    is "{$o.v} {$o.w}", '3 4', 'an itemized array names each of its elements';
}
