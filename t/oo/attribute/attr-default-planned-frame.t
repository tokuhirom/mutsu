use Test;

# A class whose attributes carry `is default(...)` takes the same planned
# method frame as any other class; inside its methods `.VAR.default` and a
# Nil store still see each attribute's own default, call after call, and
# two classes that share attribute names keep their own defaults apart.

plan 12;

class Field {
    has $.text is rw is default('');
    has $.quoted is rw is default(False);
    has $.count is rw is default(7);

    method text-default() { $!text.VAR.default }
    method count-default() { $!count.VAR.default }
    method reset-count() { $!count = Nil; $!count }
    method bump($n) { $!count = $!count + $n }
    method describe() { "$!text/$!quoted/$!count" }
}

class Other {
    has $.count is rw is default(42);
    method count-default() { $!count.VAR.default }
    method reset-count() { $!count = Nil; $!count }
}

class SubField is Field {
    method sub-describe() { self.describe ~ '!' }
}

my $f = Field.new(text => 'a');
my @seen;
for ^50 { @seen.push: $f.text-default }
is @seen.unique.join(','), '', 'a defaulted Str attribute reports its default on every call';

my @counts;
for ^50 { @counts.push: $f.count-default }
is @counts.unique.join(','), '7', 'a defaulted Int attribute reports its default on every call';

$f.bump(3) for ^10;
is $f.count, 37, 'a planned method updates a defaulted attribute';
is $f.reset-count, 7, 'a Nil store resets the attribute to its default';
is $f.describe, 'a/False/7', 'the attributes read back through a planned call';

my $o = Other.new;
my @alt;
for ^20 {
    @alt.push: $f.count-default;
    @alt.push: $o.count-default;
}
is @alt.unique.join(','), '7,42', 'alternating classes keep their own defaults apart';
is $o.reset-count, 42, 'the other class resets to its own default';
is $f.reset-count, 7, 'the first class still resets to its own default after the other ran';

my $s = SubField.new(text => 'z', count => 1);
my @sub;
for ^20 { @sub.push: $s.count-default }
is @sub.unique.join(','), '7', 'a subclass sees the inherited default';
is $s.reset-count, 7, 'a subclass Nil store resets to the inherited default';
is $s.sub-describe, 'z/False/7!', 'a subclass method calls the parent method';

my $g = Field.new;
is $g.describe, '/False/7', 'an instance built without arguments carries every default';
