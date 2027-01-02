# Packages of one file, of which the first imports names that the others, and
# the file itself, declare.
module BodyImportSiblings::Takes {
    use BodyImportConstants;
    our sub known() { KV }
    module Inner { our sub known() { KV } }
    class Own { constant KV = 5; our sub known() { KV } }
}
module BodyImportSiblings::Folded {
    constant KV = 3;
    our sub known() { KV }
    our sub in-block() { my &code = { KV }; code() }
}
module BodyImportSiblings::Typed {
    constant AT = Int;
    our sub known() { AT.^name }
}
module BodyImportSiblings::Listed {
    constant KV = [3];
    our sub known() { KV }
}
class BodyImportSiblings::Classy {
    constant KV = 4;
    our sub known() { KV }
    method asked() { KV }
}
