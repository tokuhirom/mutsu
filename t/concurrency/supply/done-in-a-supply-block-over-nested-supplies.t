use Test;

# `done` in a `whenever` of a supply block ends the block: the `whenever` gets
# no later value of a source that replays its values, and its LAST phasers do
# not run, for the source did not end.

plan 13;

sub inner { supply { whenever Supply.from-list(1..3) { emit $_ } } }
sub plain { supply { emit 1; emit 2; emit 3 } }
sub fin { done }

for &inner, &plain -> &source {
    my @got;
    my $outer = supply {
        whenever source() { @got.push: "i$_"; done; LAST { @got.push: "L" } }
    }
    $outer.tap({ @got.push: $_ }, done => { @got.push: "D" });
    is @got.join(" "), "i1 D", "&source.name(): a tap";

    @got = ();
    react { whenever $outer { @got.push: $_ } }
    is @got.join(" "), "i1", "&source.name(): a react";

    @got = ();
    my $routine = supply { whenever source() { @got.push: "i$_"; fin if $_ == 2 } };
    $routine.tap({ @got.push: $_ }, done => { @got.push: "D" });
    is @got.join(" "), "i1 i2 D", "&source.name(): the done of a routine";
}

my @got;
my $both = supply {
    whenever inner() { emit "i$_"; done if $_ == 2 }
    whenever Supply.from-list(8..9) { emit $_ }
}
$both.tap({ @got.push: $_ }, done => { @got.push: "D" });
is @got.join(" "), "i1 i2 D", 'a later whenever does not start';

@got = ();
$both = supply { whenever Supply.from-list(1..3) { emit $_ }; CLOSE { @got.push: "C" }; done };
$both.tap({ @got.push: $_ }, done => { @got.push: "D" });
is @got.join(" "), "C D", 'CLOSE runs when the block itself ends with done';

@got = ();
react { whenever plain() { @got.push: $_; done; LAST { @got.push: "L" } } }
is @got.join(" "), "1", 'LAST does not run after the done of a react';

@got = ();
react { whenever plain() { @got.push: $_; LAST { @got.push: "L" } } }
is @got.join(" "), "1 2 3 L", '... and runs when the source ends';

@got = ();
my $last = supply { whenever inner() { emit $_; LAST { emit "L"; done } } };
$last.tap({ @got.push: $_ }, done => { @got.push: "D" });
is @got.join(" "), "1 2 3 L D", 'done in LAST ends the block after it';

# With a source that is still to come.
for True, False -> $by-routine {
    my $live = Supplier.new;
    sub live { supply { whenever $live.Supply { emit $_; if $_ == 2 { $by-routine ?? fin() !! done } } } }
    @got = ();
    react {
        whenever live() { @got.push: $_; done if $_ == 2; LAST { @got.push: "L" } }
        whenever Promise.kept { $live.emit($_) for 1..4 }
    }
    is @got.join(" "), "1 2", "the source ends itself at the same value ({ $by-routine ?? "routine" !! "block" })";
}
