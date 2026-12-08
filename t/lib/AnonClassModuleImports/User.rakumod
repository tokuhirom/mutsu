# Builds an anonymous class in a method; its own method calls `Logger::line`,
# which only this module imports (Getopt::Advance's Parser, #20519).
unit module AnonClassModuleImports::User;
use AnonClassModuleImports::Log;

class Maker is export {
    method make() {
        class :: { method run($x) { Logger::line($x) } }.new
    }
    method named($x) { Logger::line($x) }
}
