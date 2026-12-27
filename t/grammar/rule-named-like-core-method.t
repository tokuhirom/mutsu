use v6;
use Test;

# A rule is a method of its grammar, so it comes before the method of the same
# name that the grammar inherits from Match, Cool or Any.

plan 14;

{
    grammar NoArg { method TOP { self.one }; token one { b } }
    is ~NoArg.parse("b"), "b", 'self.one calls token one, not Any.one';
    is (^3).map({ ~NoArg.parse("b") }), "b b b", 'and does so on every call';
}

{
    grammar WithArg { method TOP { self.first("b") }; token first($a) { b } }
    is ~WithArg.parse("b"), "b", 'token first($a) takes the argument';
}

{
    grammar Many {
        method a { self.elems }
        method b { self.join("x") }
        method c { self.words(1) }
        method d { self.any(1) }
        method e { self.head }
        token elems { b }
        token join($) { b }
        token words($) { b }
        token any($) { b }
        token head { b }
    }
    is ~Many.parse("b", :rule($_)), "b", "a rule named like a core method, called from '$_'"
        for <a b c d e>;
}

{
    grammar Quoted { method TOP { self."one"() }; token one { b } }
    is ~Quoted.parse("b"), "b", 'a quoted method name';
    grammar Maybe { method TOP { self.?one }; token one { b } }
    is ~Maybe.parse("b"), "b", 'self.?one';
}

{
    role HasOne { token one { b } }
    grammar FromRole does HasOne { method TOP { self.one } }
    grammar Child is FromRole { }
    is ~Child.parse("b"), "b", 'a rule composed from a role and inherited';
}

{
    grammar Proto { proto token value {*}; token value:sym<a> { a }; method v { self.value } }
    is ~Proto.parse("a", :rule<v>), "a", 'a proto rule';
}

{
    grammar Listed { token TOP { <list> }; token list { \w+ % "," } }
    my $match = Listed.parse("a,b");
    is ~$match<list>, "a,b", 'the rule still works as a subrule';
    is (1, 2).first, 1, 'other values keep the core method';
}
