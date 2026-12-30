#!/usr/bin/perl
use strict;
use warnings;

my $text = "The quick brown fox";

if ($text =~ m/quick/) {
    print "matched quick\n";
}

if ($text !~ m/slow/) {
    print "does not match slow\n";
}

(my $copy = $text) =~ s/quick/slow/;
print "$copy\n";

my $csv = "a,b,,c";
$csv =~ tr/a-z/A-Z/;
print "$csv\n";

my $pattern = qr/[0-9]+/;

my @words = qw/one two three/;
print "@words\n";
