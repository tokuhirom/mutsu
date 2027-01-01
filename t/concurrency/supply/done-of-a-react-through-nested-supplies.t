use Test;

# `done` in a `whenever` ends the react it is written in, also when the values
# come from a supply block that replays them out of a `whenever` of its own.
# The `emit` that finds its reader over ends every block on the way, and must
# not be taken for a `done` of the innermost one.

plan 9;

sub inner { supply { whenever Supply.from-list(1..3) { emit $_ } } }
sub middle { supply { whenever inner() { emit $_ } } }
sub fin { done }

my @got;
react {
    whenever inner() { @got.push: "i$_"; done }
    whenever Supply.from-list(1..4) { @got.push: "e$_" }
}
is @got.join(" "), "i1", 'done ends the react, and no later whenever runs';

@got = ();
react {
    whenever inner() { @got.push: "i$_"; fin }
    whenever Supply.from-list(1..4) { @got.push: "e$_" }
}
is @got.join(" "), "i1", '... so does the done of a routine';

@got = ();
react { whenever inner() { @got.push: "i$_"; done; LAST { @got.push: "L" } } }
is @got.join(" "), "i1", 'LAST does not run after done';

@got = ();
react {
    whenever Supply.from-list(1..3) {
        @got.push: "a$_";
        whenever inner() { @got.push: "i$_"; done }
    }
}
is @got.join(" "), "a1 a2 a3 i1", 'done ends a react with several inner taps';

@got = ();
react {
    whenever middle() { @got.push: "i$_"; done }
    whenever Supply.from-list(1..4) { @got.push: "e$_" }
}
is @got.join(" "), "i1", 'through two blocks';

@got = ();
my $outer = supply {
    whenever inner() { emit "i$_"; done }
    whenever Supply.from-list(1..4) { emit "e$_" }
}
react {
    whenever $outer { @got.push: $_ }
    whenever Supply.from-list(7..8) { @got.push: $_ }
}
is @got.join(" "), "i1 7 8", 'done of a supply block between leaves the react alone';

# What a done of the block itself does stays as it was.
sub ending { supply { whenever Supply.from-list(1..3) { emit $_; done if $_ == 2 } } }
sub ending-by-routine { supply { whenever Supply.from-list(1..3) { emit $_; fin if $_ == 2 } } }
for &ending, &ending-by-routine -> &source {
    @got = ();
    react {
        whenever source() { @got.push: "i$_" }
        whenever Supply.from-list(1..2) { @got.push: "e$_" }
    }
    is @got.join(" "), "i1 i2 e1 e2", "&source.name(): the done of the block ends that block only";
}

@got = ();
react { whenever inner() { @got.push: "i$_"; done if $_ == 2 } }
is @got.join(" "), "i1 i2", 'done at a later value';
