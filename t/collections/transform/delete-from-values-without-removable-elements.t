use Test;

# `:delete` of a position of a value that is no Array is refused.

plan 5;

my sub refused(&code, Str $type) {
    throws-like &code, Exception, message => "Can not remove elements from a $type", $type;
}

my $range = 1..3;
refused { $range[0]:delete }, 'Range';
my $seq = (1, 2).map({ $_ });
refused { $seq[0]:delete }, 'Seq';
my $capture = \(1, 2);
refused { $capture[0]:delete }, 'Capture';
my $str = 'abc';
refused { $str[0]:delete }, 'Str';
my $int = 5;
refused { $int[0]:delete }, 'Int';
