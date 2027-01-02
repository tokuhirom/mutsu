use Test;

# A write that the child does not read yet does not hold the caller, and a
# program that could not be started tells its error code (#26116).

plan 9;

{
    my $proc = Proc::Async.new('sh', '-c', 'sleep 0.3; wc -c', :w);
    my $out = '';
    $proc.stdout.tap({ $out ~= $_ });
    my $done = $proc.start;
    await $proc.ready;
    my $large = $proc.write(Blob.new(65 xx 300_000));
    is $large.status, Planned, 'a large write is not done';
    my $small = $proc.write(Blob.new(65 xx 3));
    my $text = $proc.say('ab');
    await $text;
    is $large.status, Kept, 'the writes are made in order';
    is $small.status, Kept, 'the small one too';
    is $large.result, 300_000, 'the bytes of the large one';
    $proc.close-stdin;
    await $done;
    is $out.trim, '300006', 'the child got all of it';
}
{
    my $proc = Proc::Async.new('sleep', '0.3', :w);
    my $done = $proc.start;
    await $proc.ready;
    my $write = $proc.write(Blob.new(65 xx 300_000));
    try await $write;
    is $write.status, Broken, 'the child ended without reading';
    await $done;
}
{
    my $proc = Proc::Async.new('/nonexistent/program');
    try await $proc.start;
    ok $! ~~ X::OS, 'a program that does not exist';
    ok $!.error-code.defined, 'has an error code';
    isnt $!.error-code, 0, 'that is not 0';
}
