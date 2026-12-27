unit module EndsWithExportPackage;
my package EXPORT::DEFAULT {
    our subset LongText of Str where *.chars > 1;
}
