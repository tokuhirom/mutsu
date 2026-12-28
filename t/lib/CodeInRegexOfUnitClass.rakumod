unit class CodeInRegexOfUnitClass;
my grammar Inner { token TOP { a { make 1 } } }
method parsed(CodeInRegexOfUnitClass:U:) { Inner.parse("a").made }
