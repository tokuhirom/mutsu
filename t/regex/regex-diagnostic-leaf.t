use Test;

plan 3;

# Structural regex diagnostics retain their exception type and payload while
# their constructors move below the runtime parser.
throws-like q[/ m ** 1..-1 /], X::Comp::Group,
    'a malformed range groups its compile-time diagnostics';
throws-like q[/ : /], X::Syntax::Regex::SolitaryBacktrackControl,
    'a solitary backtrack control reports its syntax exception';
throws-like q[/ :foo m /], X::Syntax::Regex::UnrecognizedModifier,
    modifier => 'foo', 'an unknown modifier retains its .modifier attribute';
