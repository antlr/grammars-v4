#!/usr/bin/perl
use strict;
use warnings;

my $x = 5;

if ($x > 10) {
    print "big\n";
} elsif ($x > 3) {
    print "medium\n";
} else {
    print "small\n";
}

unless ($x == 0) {
    print "not zero\n";
}

print "also small\n" if $x < 10;
print "skip\n" unless $x < 10;

my $i = 0;
while ($i < 3) {
    print "i=$i\n";
    $i++;
}

my $j = 0;
until ($j >= 3) {
    $j++;
}

for (my $k = 0; $k < 5; $k++) {
    next if $k == 1;
    last if $k == 4;
    print "k=$k\n";
}

OUTER: for my $a (1 .. 3) {
    for my $b (1 .. 3) {
        next OUTER if $b == 2;
        print "a=$a b=$b\n";
    }
}

my $n = 0;
do {
    $n++;
} while ($n < 3);
