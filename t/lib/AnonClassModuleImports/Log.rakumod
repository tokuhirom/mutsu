# A class with `our sub`s that another module imports (#20519).
unit module AnonClassModuleImports::Log;

class Logger is export {
    our sub line(Str $s) { "log:$s" }
}
