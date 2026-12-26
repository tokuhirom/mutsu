use Test;

# `.split` of a live Supply waits for the text to end, then emits the parts.

plan 3;

sub parts(@texts, |args) {
    my $supplier = Supplier.new;
    my @got;
    $supplier.Supply.split(|args).tap({ @got.push($_) });
    $supplier.emit($_) for @texts;
    $supplier.done;
    @got
}

is-deeply parts(<b1 b2>, 'b'), ['', '1', '2'], 'a string';
is-deeply parts(<a 1b>, /\d/), ['a', 'b'], 'a regex';
is-deeply parts(<a 1b>, 'a', 2), ['', '1b'], 'with a limit';
