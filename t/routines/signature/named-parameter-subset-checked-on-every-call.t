use Test;

plan 6;

# A call site that ran before checks the value of a named parameter whose type
# is a subset again.

sub plain(UInt :$d = 7) { $d }
class Made {
    has $.d;
    method new(UInt :$d = 7) { self.bless(:$d) }
    method ask(UInt :$d = 7) { $d }
}

sub tried(&code, @values) {
    @values.map({ (try code($_)) // 'died' }).join(' ')
}

my @values = 1, 2, -3, 4, -5, 6;
my $expected = '1 2 died 4 died 6';

is tried({ plain(d => $_) }, @values),            $expected, 'a sub';
is tried({ Made.new(d => $_).d }, @values),       $expected, 'a method new';
is tried({ Made.new.ask(d => $_) }, @values),     $expected, 'any other method';
is tried({ plain(:d($_)) }, @values),             $expected, 'spelled as a colonpair';
is (^4).map({ Made.new.d }).join(' '), '7 7 7 7', 'the default without an argument';
throws-like { Made.new(d => -1) }, Exception, 'the refusal is an exception';
