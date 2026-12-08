# A class whose routines read its own enum members under the class's short
# name (Getopt::Advance's `Debug`, #20504).
unit module QualifiedEnumShortPrefix::Decl;

class Level is export {
    enum < LOW MID HIGH >;
    our sub high() { Level::HIGH }
    our sub mid-int() { Level::MID.Int }
}
