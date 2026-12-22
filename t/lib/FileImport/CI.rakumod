use FileImport::Git;

# A type named exactly as the file's module.
role FileImport::CI is export { method hi() { ... } }

class FileImport::NativeCI does FileImport::CI is export {
    has $!git = Git.new;
    has $.kind = Git;
    method hi() { $!git.hi }
    method type() { Git }
    method typed() { my Git $g .= new; $g.hi }
    method matches($x) { $x ~~ Git }
    method param(Git $x) { $x.hi }
}

class FileImport::NestedCI is export {
    class Git { method hi { "hi from the nested class" } }
    has $!git = Git.new;
    method hi() { $!git.hi }
}
