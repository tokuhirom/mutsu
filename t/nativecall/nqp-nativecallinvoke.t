use Test;
use nqp;
use NativeCall;

plan 4;

my class Callsite is repr<NativeCall> { }

my $site := nqp::create(Callsite);
nqp::buildnativecall($site, '', 'abs', '',
    nqp::list(nqp::hash('type', 'int')), nqp::hash('type', 'int'));

is nqp::nativecallinvoke(Int, $site, nqp::list(-6)), 6,
    'nativecallinvoke calls a built callsite';

my $value = -9;
is nqp::nativecallinvoke(Int, $site, nqp::list(nqp::decont($value))), 9,
    'nativecallinvoke accepts a decontainerized variable';

is nqp::nativecall(Int, $site, nqp::list(-7)), 7,
    'nativecall shares the same callsite and marshalling';

my $void-site := nqp::create(Callsite);
nqp::buildnativecall($void-site, '', 'srand', '',
    nqp::list(nqp::hash('type', 'uint')), nqp::hash('type', 'void'));
ok nqp::nativecallinvoke(Mu, $void-site, nqp::list(1)) =:= Mu,
    'nativecallinvoke boxes a void return as the requested type object';
