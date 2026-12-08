# Loads the other family first, as Math::DistanceFunctionish does.
use ImportedProtoKept::Other;
unit role ImportedProtoKept::Loader;
method probe($a, $b) { ImportedProtoKept::Other::ipk($a, $b) }
