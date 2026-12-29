use Test;
plan 8;

# SQL::Abstract::Source.COERCE has several Map candidates, each accepting
# different named parts of a single positional argument (#25364).
role Source {
    multi method render(Map (:$table)) { "table $table" }
    multi method render(Map (:$query)) { "query $query" }
    multi method render(Map (:$query)) { 'duplicate' }
}
class View does Source {}
is Source.render({ :query<inner> }), 'query inner', 'the role retains the second shape';
is View.render({ :table<outer> }), 'table outer', 'the class retains the first shape';
is View.render({ :query<inner> }), 'query inner', 'a repeated shape keeps the first candidate';

role TypedParts {
    multi method pick(Map (Int :$key)) { 'int' }
    multi method pick(Map (Str :$key)) { 'str' }
}
class Picker does TypedParts {}
is Picker.pick({ :key<abc> }), 'str', 'the type of a part can distinguish candidates';
is Picker.pick({ :key(3) }), 'int', 'the original typed candidate still works';

class Extended does Source {
    multi method render(Map (:$join)) { 'join' }
}
is Extended.render({ :query<inner> }), 'query inner', 'a new shape does not shadow the role';

role NamedParts {
    multi method read(:$value (:$a)) { 'a' }
    multi method read(:$value (:$b)) { 'b' }
}
class Reader does NamedParts {}
is Reader.read(value => { :a }), 'a', 'a named argument can destructure too';
is Reader.read(value => { :b }), 'b', 'both named sub-signatures survive composition';
