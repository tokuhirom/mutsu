unit module MBRUNested;
my @log;
sub mbru-nested is export {
    { BEGIN { note "MBRUNested begin"; @log.push: "a".uc } }
    @log.join(',')
}
