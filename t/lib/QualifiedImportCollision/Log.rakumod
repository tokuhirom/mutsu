unit module QualifiedImportCollision::Log;

our sub line(Str $text) { "module:$text" }
our sub only-module { 'module only' }

class Log is export {
    our sub line(Str $text) { "class:$text" }
    our sub only-class { 'class only' }
}
