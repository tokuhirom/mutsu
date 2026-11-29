use Test;

# A bare word in a hot loop body that the JIT compiles (`Dog.new` in a
# `for 1..N` body) is answered by the `bareword_step` shim from its site memo;
# every answer must equal the interpreter's, and what the memo does not hold
# (a routine call, a shadowing lexical) must still resolve through the full
# path.

plan 7;

class Animal { has $.name }
class Dog is Animal { has $.breed }
enum Color <Red Green Blue>;
sub greeting { 'hi' }

my $n = 0;
for 1..300 -> $i {
    my $d = Dog.new(name => 'Rex', breed => 'Lab');
    $n++ if $d ~~ Animal && $d.WHAT === Dog;
}
is $n, 300, 'a class name in a JIT loop body answers its type object';

my $greens = 0;
for 1..300 -> $i { $greens++ if Green == 1 }
is $greens, 300, 'an enum value in a JIT loop body';

my @said;
for 1..300 -> $i { @said.push(greeting) }
is-deeply @said.unique.List, ('hi',), 'a bare routine call in a JIT loop body still calls it';

my $types = 0;
for 1..300 -> $i { $types++ if Int.^name eq 'Int' && Str ~~ Cool }
is $types, 300, 'core type names in a JIT loop body';

# A lexical of the class's spelling shadows the memoized type object.
sub shadowed() {
    my @seen;
    for 1..300 -> $i {
        @seen.push(Dog.^name);
        if $i == 200 {
            my \Dog = Animal;
            @seen.push(Dog.^name);
        }
    }
    @seen
}
my @seen = shadowed();
is @seen.elems, 301, 'every iteration ran';
is @seen[200], 'Animal', 'a shadowing lexical answers inside its block';
is @seen[*-1], 'Dog', 'and the class answers again after it';
