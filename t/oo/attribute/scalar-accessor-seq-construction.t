use Test;

plan 10;

class SeqAttribute {
    has $.value;
    method raw { $!value }
}

my $seq = SeqAttribute.new(value => (1, 2).Seq);
is $seq.value.raku, '(1, 2).Seq', 'generated accessor returns a bare Seq';
is $seq.raw.raku, '$((1, 2).Seq)', 'direct attribute read retains Scalar itemization';
is $seq.value.VAR.^name, 'Seq', 'generated accessor returns the Seq value';
is $seq.value.elems, 2, 'accessor read does not consume the Seq';

my $list = SeqAttribute.new(value => (1, 2));
is $list.value.raku, '(1, 2)', 'generated accessor still deitemizes a List';
is $list.raw.raku, '$(1, 2)', 'direct List attribute read stays itemized';

class RwSeqAttribute { has $.value is rw }
is RwSeqAttribute.new(value => (1, 2).Seq).value.raku,
    '$((1, 2).Seq)', 'rw accessor retains the Scalar container';

class ForwardedSeqAttribute {
    has $.value;
    method new(*%args) { self.bless(|%args) }
}
is ForwardedSeqAttribute.new(value => (1, 2).Seq).value.raku,
    '(1, 2).Seq', 'forwarding constructor returns the bare Seq';

class DefaultSeqAttribute { has $.value = (3, 4).Seq }
is DefaultSeqAttribute.new.value.raku,
    '(3, 4).Seq', 'a Seq attribute initializer also reads back bare';

my @instances = SeqAttribute.new(value => (5, 6).Seq), SeqAttribute.new(value => (7, 8).Seq);
is @instances.map({ .value.raku }).join(' | '), '(5, 6).Seq | (7, 8).Seq',
    'repeated accessor reads use each instance and keep its Seq bare';
