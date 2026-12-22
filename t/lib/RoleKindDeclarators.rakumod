# Declarators whose metaclass is not a class metaclass (#9926).
my @log;

class LoggingRoleHOW is Metamodel::ParametricRoleHOW {
    method new_type(|c) { @log.push("new_type {c<name>}"); callsame }
    method add_role(Mu $obj, Mu $role) { @log.push("add_role {$role.^name}"); callsame }
    method add_attribute(Mu $obj, $attr) { @log.push("add_attribute {$attr.name}"); callsame }
    method add_method(Mu $obj, $name, $code, |) { @log.push("add_method $name"); callsame }
    method add_multi_method(Mu $obj, $name, $code, |) { @log.push("add_multi_method $name"); callsame }
    method add_private_method(Mu $obj, $name, $code, |) { @log.push("add_private_method $name"); callsame }
    method compose(Mu $obj, |) { @log.push("compose {self.name($obj)}"); callsame }
}

class ExtendingRoleHOW is Metamodel::ParametricRoleHOW {
    method add_method(Mu $obj, $name, $code, |) {
        $code.wrap(-> |c { '<' ~ callsame() ~ '>' }) if $name eq 'wrapped';
        callsame
    }
    method compose(Mu $obj, |) {
        self.add_method($obj, 'extra', method { 'extra ' ~ self.wrapped });
        self.add_attribute: $obj, Attribute.new:
            :name('$!added'), :type(Mu), :package($obj), :has_accessor;
        callsame
    }
}

class LoggingClassHOW is Metamodel::ClassHOW {
    method new_type(|c) { @log.push("new_type {c<name>}"); callsame }
}

class TaggedGrammarHOW is Metamodel::GrammarHOW {
    method tag() { 'tagged' }
}

sub how-log is export { my @seen = @log; @log = (); @seen.join('; ') }

my package EXPORTHOW {
    package DECLARE {
        constant logged-role = LoggingRoleHOW;
        constant extended-role = ExtendingRoleHOW;
        constant logged-class = LoggingClassHOW;
        constant tagged-grammar = TaggedGrammarHOW;
    }
}
