unit module ClassUnderImportedRole::Chart;
use ClassUnderImportedRole::Registry;
my constant WIDTH = 60;
class Backend::Chart does Backend { method name { "chart" } }
register-backend(Backend::Chart.new);
our sub chart-width() is export { WIDTH }
our sub chart-does-role() is export { Backend::Chart.new ~~ Backend }
