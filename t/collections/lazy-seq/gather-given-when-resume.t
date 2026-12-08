use Test;

# A lazy pull of a `gather` suspends at a `take` and resumes there. A `take`
# inside a `given` / `when` / `default` clause must resume inside the clause,
# neither repeating it nor dropping the rest of it (#20566).

plan 12;

is-deeply (gather { given "x" { default { take 2 } } }).map({ $_ }).List,
    (2,), 'a single take in default comes out once';
is-deeply (gather { given "x" { default { take 2; take 3 } } }).map({ $_ }).List,
    (2, 3), 'every take in a default clause comes out';
is-deeply (gather { given "x" { when "x" { take 2; take 3 } } }).map({ $_ }).List,
    (2, 3), 'every take in a when clause comes out';
is-deeply (gather { given "x" { take 1; when "x" { take 2; take 3 }; take 9 }; take 4 }).map({ $_ }).List,
    (1, 2, 3, 4), 'the given ends after its matched clause, then the gather goes on';
is-deeply (gather {
    for 1..3 {
        given $_ { when 2 { take "two"; take "deux" }; default { take $_; take $_ * 10 } }
    }
}).map({ $_ }).List, (1, 10, "two", "deux", 3, 30), 'clauses inside a for loop resume per iteration';

my $v = 5;
my $g = gather { given $v { $_ = 6; take $_; take $_ + 1; default { take "d$_" } } };
is $g[0], 6, 'a take directly in the given body';
is $g[2], 'd6', 'the topic the body assigned survives the suspension';

is-deeply (gather { given 1 { when 1 { take 1; take 2; proceed }; default { take 3 } } }).map({ $_ }).List,
    (1, 2, 3), 'proceed after a resumed when reaches the next clause';

my @l = lazy gather { given "a" { default { for 1..* { take $_ } } } };
is-deeply @l[^5], (1, 2, 3, 4, 5), 'an infinite loop inside default stays lazy';

is-deeply (gather { given "x" { take 1 when "x"; take 2 } }).map({ $_ }).List,
    (1, 2), 'a postfix when is not a clause';

my $x = 1;
my $h = gather { given $x { take 1; $_ = 42; take 2 } };
is $h[1], 2, 'the given body runs on after a resume';
is $x, 42, 'the resumed body still writes through to the given source';
