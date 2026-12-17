unit module ClassUnderImportedRole::Plot;
use ClassUnderImportedRole::Registry;
class Backend::Plot does Backend { method name { "plot" } }
register-backend(Backend::Plot.new);
our sub plot-class-name() is export { Backend::Plot.^name }
our sub make-plot() is export { Backend::Plot.new }
