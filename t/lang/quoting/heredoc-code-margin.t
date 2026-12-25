use Test;

# The margin of an interpolating heredoc is measured on its text, not on the
# lines of the code inside it.

plan 5;

is qq:to/E/, "a x\n    y\n z b\n", 'a string inside code over several lines keeps its spaces';
  a {"x
    y
 z"} b
  E

is qq:to/E/, "a 3 b\n", 'code that starts a line at column 0';
  a {
1 + 2
} b
  E

is qq:to/E/, "a 3 b\nc\n", 'a contextualizer over several lines';
  a $(1 +
2) b
  c
  E

sub worries($code) {
    my $worry = '';
    {
        EVAL $code;
        CONTROL { when CX::Warn { $worry ~= .message; .resume } }
    }
    $worry
}
is worries("my \$t = qq:to/E/;\n  a \{\n1\n\} b\n  E\n"), '', 'code to the left of the margin is no worry';
is q:to/E/, "a \{1\n  b\n", 'a literal heredoc has no code';
  a {1
    b
  E
