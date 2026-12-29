#!/usr/bin/perl
use strict;
use warnings;
use feature qw/say/;

package MyApp::Util;

sub trim {
    my ($s) = @_;
    return $s;
}

package main;

my @args = @ARGV;
my $count = scalar(@args);

for my $arg (@args) {
    print "arg: $arg\n";
}

my $env_path = $ENV{PATH};

my $result = eval {
    1 + 1;
};

print "wantarray in void: ", defined(wantarray()) ? "yes" : "no", "\n";

__END__
This text after __END__ is not Perl code and should be ignored by the
grammar entirely, including things that would otherwise look like syntax
errors: $$$ ### {{{ )))
