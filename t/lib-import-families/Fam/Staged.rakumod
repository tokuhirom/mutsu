unit module Fam::Staged;
our class Stage {
    method run(&body) {
        my $*depth = 5;
        my proto process($a) is export { "proto $a $*depth" }
        my sub plain($a) is export { "sub $a $*depth" }
        body()
    }
}
my sub staged(&body) is export { Stage.run(&body) }
