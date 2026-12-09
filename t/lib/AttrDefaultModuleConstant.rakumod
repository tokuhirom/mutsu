unit class AttrDefaultModuleConstant;

# The attribute defaults read the module's own constants, which a caller may
# shadow with constants of the same name (#20613).
constant K = Blob.new(13, 10);
constant L = 'module';
has Blob $.boundary;
has Blob $!begin = K ~ self.boundary;
has $.label = L;
method begin() { $!begin }
