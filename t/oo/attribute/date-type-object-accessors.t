use Test;
plan 20;

# What the methods of Date and DateTime say to a type object (#23634).
for Date, DateTime -> $type {
    for <year month day week day-of-year yyyy-mm-dd> -> $method {
        throws-like { $type."$method"() }, Exception, "{$type.^name}.$method",
            message => "Cannot look up attributes in a {$type.^name} type object. Did you forget a '.new'?";
    }
    throws-like { $type.day-of-week }, X::Parameter::InvalidConcreteness, "{$type.^name}.day-of-week";
    throws-like { $type.later(:1day) }, X::Multi::NoMatch, "{$type.^name}.later";
}
throws-like { DateTime.hour }, Exception, 'DateTime.hour', message => /'Cannot look up attributes'/;
throws-like { Date.hour }, X::Method::NotFound, 'Date has no hour';
class Day is Date { }
throws-like { Day.year }, Exception, 'a subclass',
    message => "Cannot look up attributes in a Day type object. Did you forget a '.new'?";
throws-like { DateTime.in-timezone(3) }, X::Parameter::InvalidConcreteness, 'DateTime.in-timezone';
