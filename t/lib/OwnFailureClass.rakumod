# Fixture for t/modules/import-export/import-class-spelled-like-failure.t (#24712):
# exported classes of a module spelled like a core type.
class Failure is export {
    has $.file;
}
class FailureHolder is export {
    has Failure $.one is rw;
    has Failure @.many;
    my @.shared of Failure;
    my Failure @.typed;
    method make($file) { my Failure $made = Failure.new(:$file); $made }
}
