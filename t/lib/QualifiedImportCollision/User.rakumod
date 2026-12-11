unit module QualifiedImportCollision::User;
use QualifiedImportCollision::Log;

class Maker is export {
    method named($text) { Log::line($text) }
    method only-class { Log::only-class() }
    method only-module { Log::only-module() }
    method explicit-module($text) { QualifiedImportCollision::Log::line($text) }
}
