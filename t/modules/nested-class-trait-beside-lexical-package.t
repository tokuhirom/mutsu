use Test;

# What a class trait mixes into the HOW stays when a `my package` in the same
# module block makes the classes be declared ahead of it (#24428, Red's
# migration data: `my package A { }; model A::C is table<c> { }`).

plan 5;

role TableHOW[$table] { method table(|) { $table } }
my @ran;
multi trait_mod:<is>(Mu:U $type, Str :$table!) {
    @ran.push: $table;
    $type.HOW does TableHOW[$table]
}

{
    module Ns {
        my package A { }
        class A::C is table<c> { has $.a }
        our sub it { A::C }
    }
    is Ns::it().HOW.table, 'c', 'a qualified class under the lexical package';
    is Ns::it().new(a => 3).a, 3, 'the class itself works';
}

{
    module Nt {
        class B::D is table<d> { has $.a }
        our sub it { B::D }
    }
    is Nt::it().HOW.table, 'd', 'without the lexical package';
}

my $got = do {
    module Nu {
        my package E { }
        class E::F is table<f> { }
        class G is table<g> { }
        our sub it { E::F, G }
    }
    Nu::it()
}
is $got.map({ .HOW.table }).join(','), 'f,g', 'in a `do` block, beside a plain class';
is @ran.sort.join(','), 'c,d,f,g', 'each trait ran once';
