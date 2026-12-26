use Test;

# A `my role` of a role body that a method's frame captured still names its
# type when a call ranks the multi candidates (#24414, #24420): the narrower
# candidate wins over the one that would call itself for ever.

plan 4;

class Text { ... }
role Node { has $.parent is rw }
class Text does Node { }
class Element does Node { }

role Serial[Str :$n] {
    my role Wrapped { has Str $.ns is rw }
    my role Named { has $.n is rw }
    my role Custom[&how] { has &.how = &how }
    my subset Typed of Node where * ~~ Text | Wrapped;
    my class Holder { has $.q }

    multi sub take-apart(Element $e where * !~~ Wrapped, |c) { $e does Wrapped; take-apart($e, |c) }
    multi sub take-apart(Typed $e, Custom $a, $obj, Str :$namespace) { "custom" }
    multi sub take-apart(Wrapped $e, Named $a, Str $obj, Str :$namespace is copy) { "string" }
    multi sub take-apart(Wrapped $e is copy, Attribute $a, Mu $obj, Str :$namespace, Bool :$outer) { "any" }

    method attribute { my $a = Holder.^attributes[0]; $a does Named; $a does Custom[sub ($v) { $v }]; $a }
    method string { take-apart(Element.new, self.attribute, Str, namespace => "x") }
    method number { take-apart(Element.new, self.attribute, Int, namespace => "x") }
}
class Doc does Serial[n => "doc"] { }

is Doc.string, "string", 'the candidate narrower in the third parameter wins';
is Doc.new.string, "string", 'on an instance too';
is Doc.string, "string", 'and on a later call';
is Doc.number, "custom", 'the other candidate still takes what is no Str';
