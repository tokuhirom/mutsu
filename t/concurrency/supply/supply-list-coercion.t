use Test;

plan 5;

my $cold = supply { emit 42; emit 43 }
is $cold.List.^name, 'List', 'Supply.List returns a List';
is-deeply $cold.List, (42, 43), 'Supply.List pulls values from a supply block';
is-deeply Supply.from-list(<a b>).List, <a b>, 'Supply.List reads a static supply';
is-deeply (supply {}).List, (), 'Supply.List of an empty supply is an empty List';

my $live = supply {
    whenever <a b>.Supply { emit $_ }
    whenever Supply.interval(60) { }
};
my @got;
for $live.List -> $value {
    @got.push($value);
    last if @got == 2;
}
is-deeply @got, ['a', 'b'], 'Supply.List yields live values before the source is done';
